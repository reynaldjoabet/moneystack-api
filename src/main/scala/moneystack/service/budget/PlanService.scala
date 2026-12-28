package moneystack.service.budget

import java.time.LocalDate

import zio.{Schedule as _, *}

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.repository.budget.{
  CatalogRepository,
  PlanRepository,
  TransactionRepository,
  WalletRepository
}
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import BudgetChecks.*

/**
  * Looking ahead: budgets with period status, schedules (subscriptions, bills, instalments,
  * repeating items) with upcoming occurrences and payment, and objectives (savings goals, money
  * lent or borrowed). The reports themselves are the shared pure functions in `Reports` and
  * `Periods`.
  */
final class PlanService(
    database: CommonDatabase,
    loader: BudgetDataLoader,
    wallets: WalletRepository,
    catalog: CatalogRepository,
    plans: PlanRepository
) {

  import PlanService.*

  // ---- budgets ----

  def createBudget(owner: Subject, request: NewBudget): IO[BudgetError, Budget] =
    for {
      ownWallets <- wallets.owned(owner)
      categories <- catalog.categories(owner)
      len         = request.periodLength.getOrElse(1)
      _          <- check(request.amountMinor > 0, BudgetError.Invalid("the amount must be positive"))
      _          <- check(len >= 1 && len <= 366, BudgetError.Invalid("the period length must be 1-366"))
      _          <- check(
             request.recurrence != Recurrence.Custom || request.endDate.isDefined,
             BudgetError.Invalid("a custom budget needs an end date")
           )
      _ <- check(
             request.endDate.forall(!_.isBefore(request.startDate)),
             BudgetError.Invalid("the end date is before the start")
           )
      _ <- ZIO.foreachDiscard(request.walletIds.getOrElse(Nil))(w =>
             check(ownWallets.exists(_.id == w), BudgetError.WalletNotFound(w))
           )
      chosen = request.categoryIds.getOrElse(Nil) ++ request.excludedCategoryIds.getOrElse(
                 Nil
               ) ++ request.categoryLimits.getOrElse(Nil).map(_.categoryId)
      _ <-
        ZIO.foreachDiscard(chosen)(c =>
          check(categories.exists(_.id == c), BudgetError.CategoryNotFound(c))
        )
      _ <- check(
             request.categoryLimits.getOrElse(Nil).forall(_.amountMinor > 0),
             BudgetError.Invalid("category limits must be positive")
           )
      id  <- uuid
      now <- Clock.instant
      out <- plans.createBudget(
               Budget(
                 BudgetId.assume(id),
                 owner,
                 request.name,
                 request.amountMinor,
                 request.currency,
                 request.recurrence,
                 len,
                 request.startDate,
                 request.endDate,
                 request.walletIds.getOrElse(Nil).distinct,
                 request.categoryIds.getOrElse(Nil).distinct,
                 request.excludedCategoryIds.getOrElse(Nil).distinct,
                 request.income.getOrElse(false),
                 request.rollover.getOrElse(false),
                 request.categoryLimits.getOrElse(Nil).distinctBy(_.categoryId),
                 request.pinned.getOrElse(false),
                 archived = false,
                 now
               )
             )
    } yield out

  def deleteBudget(owner: Subject, id: BudgetId): IO[BudgetError, Unit] =
    plans.deleteBudget(owner, id).flatMap(deleted => check(deleted, BudgetError.BudgetNotFound(id)))

  /**
    * Every unarchived budget with its current period; budgets not running on `asOf` have no status.
    */
  def budgets(owner: Subject, asOf: LocalDate): IO[BudgetError, List[BudgetView]] =
    (plans.budgets(owner).map(_.filterNot(_.archived)) <&> plans.periodMarks(owner) <&> plans
      .schedules(owner)).flatMap { (ownBudgets, marks, schedules) =>
      // A budget reads its current period and the ones before it: one for rollover, up to 3 for the usual pace.
      val periods = ownBudgets.flatMap(b =>
        Periods
          .periodOf(b, asOf)
          .toList
          .flatMap(p =>
            Iterator
              .iterate(Option(p))(_.flatMap(Periods.previous(b, _)))
              .takeWhile(_.isDefined)
              .flatten
              .take(1 + Reports.PaceHistory)
          )
      )
      val span =
        Option.when(periods.nonEmpty)(Period(periods.map(_.from).min, periods.map(_.to).max))
      val byStart =
        marks.groupBy(_.budgetId).view.mapValues(_.map(m => m.periodStart -> m).toMap).toMap
      for {
        snapshot <- loader.reference(owner, ownBudgets.map(_.currency))
        paid     <- span.fold(ZIO.succeed(Set.empty))(loader.paid(snapshot, _))
        // Of each day, because a budget's pace looks at a part of its earlier periods
        byCurrency <- ZIO
                        .foreach(ownBudgets.map(_.currency).distinct)(c =>
                          span
                            .fold(ZIO.succeed(Nil))(
                              loader.entries(snapshot, _, c, EntryGroups(EntryDays.Each))
                            )
                            .map(c -> _)
                        )
                        .map(_.toMap)
        views <-
          ZIO.fromEither(
            ownBudgets.traverse { b =>
              Periods
                .periodOf(b, asOf)
                .fold(Right(Nil))(p =>
                  Reports
                    .planned(
                      b,
                      schedules,
                      paid,
                      p,
                      snapshot.categories,
                      snapshot.walletsById,
                      snapshot.fx
                    )
                )
                .map { planned =>
                  val marks = byStart.getOrElse(b.id, Map.empty)
                  BudgetView(
                    b,
                    Reports
                      .status(b, byCurrency(b.currency), snapshot.categories, asOf, marks, planned)
                  )
                }
            }
          )
      } yield views
    }

  private def budget(owner: Subject, id: BudgetId): IO[BudgetError, Budget] =
    plans
      .budgets(owner)
      .flatMap(budgets => found(budgets.find(_.id == id), BudgetError.BudgetNotFound(id)))

  /**
    * The budget, if `owner` has it and `start` begins one of its periods.
    */
  private def periodOf(owner: Subject, id: BudgetId, start: LocalDate): IO[BudgetError, Budget] =
    budget(owner, id).tap(b =>
      check(
        Periods.periodOf(b, start).exists(_.from.isEqual(start)),
        BudgetError.Invalid(s"$start doesn't start a period of this budget")
      )
    )

  /**
    * `start` must be the first day of one of the budget's periods. `None` clears the note.
    */
  def setPeriodNote(
      owner: Subject,
      id: BudgetId,
      start: LocalDate,
      note: Option[String]
  ): IO[BudgetError, BudgetPeriodMark] = {
    val text = note.map(_.trim).filter(_.nonEmpty)
    periodOf(owner, id, start) *>
      check(
        text.forall(_.length <= 2000),
        BudgetError.Invalid("a note is at most 2000 characters")
      ) *>
      plans.setPeriodNote(id, start, text)
  }

  /**
    * With `reset`, that period starts without the previous one's rollover.
    */
  def setRolloverReset(
      owner: Subject,
      id: BudgetId,
      start: LocalDate,
      reset: Boolean
  ): IO[BudgetError, BudgetPeriodMark] =
    periodOf(owner, id, start) *> plans.setRolloverReset(id, start, reset)

  def budgetHistory(
      owner: Subject,
      id: BudgetId,
      asOf: LocalDate,
      periods: Int
  ): IO[BudgetError, List[PeriodSpend]] =
    for {
      current             <- budget(owner, id)
      count                = periods.max(1).min(60)
      (snapshot, entries) <- spending(owner, current, asOf, count)
    } yield Reports
      .history(current, entries, snapshot.categories, asOf, count)
      .map((p, s) => PeriodSpend(p, s, current.amountMinor))

  /**
    * What was recorded in each of the last `count` periods of the budget, up to the one containing
    * `asOf`.
    */
  private def spending(
      owner: Subject,
      budget: Budget,
      asOf: LocalDate,
      count: Int
  ): IO[BudgetError, (BudgetSnapshot, List[Entry])] = {
    val periods = Periods
      .periodOf(budget, asOf)
      .toList
      .flatMap(p =>
        Iterator
          .iterate(Option(p))(_.flatMap(Periods.previous(budget, _)))
          .takeWhile(_.isDefined)
          .flatten
          .take(count)
      )
      .sortBy(_.from)
    loader.reference(owner, List(budget.currency)).flatMap { snapshot =>
      periods.headOption
        .zip(periods.lastOption)
        .fold(ZIO.succeed(Nil))((first, last) =>
          loader.entries(
            snapshot,
            Period(first.from, last.to),
            budget.currency,
            EntryGroups(EntryDays.From(periods.map(_.from)))
          )
        )
        .map(snapshot -> _)
    }
  }

  /**
    * Last and mean spending over up to `periods` (1-12) periods before the one containing `asOf`.
    */
  def budgetAverages(
      owner: Subject,
      id: BudgetId,
      asOf: LocalDate,
      periods: Int
  ): IO[BudgetError, BudgetAverages] = {
    val count = periods.max(1).min(MaxAveragePeriods)
    for {
      current             <- budget(owner, id)
      (snapshot, entries) <- spending(owner, current, asOf, count + 1)
    } yield Reports.averages(current, entries, snapshot.categories, asOf, count)
  }

  /**
    * Every transaction the budget counts in its period containing `asOf`, newest first.
    */
  def budgetTransactions(
      owner: Subject,
      id: BudgetId,
      asOf: LocalDate
  ): IO[BudgetError, PeriodTransactions] =
    for {
      current <- budget(owner, id)
      p       <-
        found(
          Periods.periodOf(current, asOf),
          BudgetError.Invalid(s"the budget isn't running on $asOf")
        )
      snapshot     <- loader.reference(owner, List(current.currency))
      entries      <- loader.entriesByTransaction(snapshot, p, current.currency)
      in            = Reports.counted(current, entries.map(_._2), p, snapshot.categories).toSet
      transactions <- loader.newest(entries.collect { case (id, entry) if in(entry) => id })
    } yield PeriodTransactions(p, transactions)

  /**
    * Spending in `period` that none of `owner`'s budgets counts, by category, in `currency`.
    */
  def unbudgeted(
      owner: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, List[CategoryTotal]] =
    for {
      budgets  <- plans.budgets(owner)
      snapshot <- loader.reference(owner, List(currency))
      // Of each day, because a budget covers only the days it runs
      entries <- loader.entries(snapshot, period, currency, EntryGroups(EntryDays.Each))
    } yield Reports.unbudgeted(budgets, entries, period, snapshot.categories)

  /**
    * The transactions behind [[unbudgeted]], newest first.
    */
  def unbudgetedTransactions(
      owner: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, PeriodTransactions] =
    for {
      budgets      <- plans.budgets(owner)
      snapshot     <- loader.reference(owner, List(currency))
      entries      <- loader.entriesByTransaction(snapshot, period, currency)
      in            = Reports.unbudgetedEntries(budgets, entries.map(_._2), period, snapshot.categories).toSet
      transactions <- loader.newest(entries.collect { case (id, entry) if in(entry) => id })
    } yield PeriodTransactions(period, transactions)

  /**
    * `owner`'s unarchived wallets day by day: what happened, what is planned, and the balance that
    * leaves.
    */
  def calendar(
      owner: Subject,
      period: Period,
      today: LocalDate,
      currency: CurrencyCode
  ): IO[BudgetError, BudgetCalendar] =
    for {
      _ <- check(
             period.days <= Calendars.MaxDays,
             BudgetError.Invalid(s"a calendar has at most ${Calendars.MaxDays} days")
           )
      ownWallets <- wallets.owned(owner).map(_.filterNot(_.archived))
      schedules  <- plans.schedules(owner)
      snapshot   <- loader.reference(owner, List(currency))
      only        = Some(ownWallets.map(_.id))
      moves      <- loader.movedByDay(
                 ownWallets,
                 if (period.from.isBefore(today)) period.from else today,
                 period.to
               )
      entries <- loader.entries(snapshot, period, currency, EntryGroups(EntryDays.Each), only)
      count   <- loader.recorded(snapshot, period, only)
      out     <- ZIO.fromEither(
               Calendars.build(
                 ownWallets,
                 moves,
                 schedules,
                 entries,
                 count,
                 period,
                 today,
                 snapshot.fx,
                 currency
               )
             )
    } yield out

  // ---- schedules ----

  def createSchedule(owner: Subject, request: NewSchedule): IO[BudgetError, Schedule] =
    for {
      ownWallets <- wallets.owned(owner)
      categories <- catalog.categories(owner)
      payees     <- catalog.payees(owner)
      _          <- check(
             ownWallets.exists(_.id == request.walletId),
             BudgetError.WalletNotFound(request.walletId)
           )
      _ <- check(
             request.txKind != TxKind.Transfer,
             BudgetError.Invalid("schedules record income or expenses")
           )
      _ <- check(request.amountMinor > 0, BudgetError.Invalid("the amount must be positive"))
      _ <- check(
             request.interval.forall(i => i >= 1 && i <= 366),
             BudgetError.Invalid("the interval must be 1-366")
           )
      _ <- check(
             request.maxOccurrences.forall(_ > 0),
             BudgetError.Invalid("max occurrences must be positive")
           )
      _ <- check(
             request.endDate.forall(!_.isBefore(request.startDate)),
             BudgetError.Invalid("the end date is before the start")
           )
      _ <- check(
             request.remindDaysBefore.forall(d => d >= 0 && d <= 60),
             BudgetError.Invalid("reminders are 0-60 days ahead")
           )
      _ <- ZIO.foreachDiscard(request.categoryId)(c =>
             check(
               categories.exists(x =>
                 x.id == c && (x.kind == CategoryKind.Income) == (request.txKind == TxKind.Income)
               ),
               BudgetError.CategoryNotFound(c)
             )
           )
      _ <- ZIO.foreachDiscard(request.categoryId.flatMap(c => categories.find(_.id == c)))(c =>
             ZIO.fromEither(Drafts.usable(c))
           )
      _ <- check(
             !request.lastDayOfMonth.contains(
               true
             ) || request.frequency == Frequency.Monthly || request.frequency == Frequency.Yearly,
             BudgetError.Invalid("the last day of the month is for monthly and yearly schedules")
           )
      _ <- ZIO.foreachDiscard(request.payeeId)(p =>
             check(payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
           )
      id  <- uuid
      now <- Clock.instant
      out <- plans.createSchedule(
               Schedule(
                 ScheduleId.assume(id),
                 owner,
                 request.kind,
                 request.title,
                 request.walletId,
                 request.txKind,
                 request.amountMinor,
                 request.categoryId,
                 request.payeeId,
                 request.note,
                 request.frequency,
                 request.interval.getOrElse(1),
                 request.startDate,
                 request.endDate,
                 request.maxOccurrences,
                 request.autoPay.getOrElse(false),
                 request.remindDaysBefore.getOrElse(3),
                 0,
                 active = true,
                 now,
                 request.lastDayOfMonth.getOrElse(false)
               )
             )
    } yield out

  def setScheduleActive(owner: Subject, id: ScheduleId, active: Boolean): UIO[Option[Schedule]] =
    plans.setScheduleActive(owner, id, active)

  /**
    * Moves the next payment only, to a day between the ones around it; `None` puts it back on its
    * own day.
    */
  def moveNext(owner: Subject, id: ScheduleId, to: Option[LocalDate]): IO[BudgetError, Schedule] =
    for {
      schedule <- owned(owner, id)
      _        <- found(Periods.nextDue(schedule), BudgetError.ScheduleFinished(id))
      _        <- check(
             to.forall(Periods.canMoveTo(schedule, _)),
             BudgetError.Invalid("the date must be between the previous payment and the one after")
           )
      moved <- plans
                 .moveNext(owner, id, schedule.nextIndex, to)
                 .someOrFail(BudgetError.Invalid("the schedule changed meanwhile; retry"))
    } yield moved

  def schedules(owner: Subject): UIO[List[ScheduleView]] =
    plans
      .schedules(owner)
      .map(_.map(s => ScheduleView(s, Periods.nextDue(s), Periods.monthlyCost(s).toLong)))

  /**
    * Unpaid occurrences up to `days` ahead, plus anything overdue.
    */
  def upcoming(owner: Subject, today: LocalDate, days: Int): UIO[List[Upcoming]] =
    (plans.schedules(owner) <&> wallets.owned(owner)).map { (schedules, ownWallets) =>
      val ccy = ownWallets.map(w => w.id -> w.currency).toMap
      schedules
        .flatMap { s =>
          Periods.occurrences(s, LocalDate.MIN, today.plusDays(days.toLong.max(0))).take(366).map {
            (_, due) =>
              Upcoming(
                s.id,
                s.title,
                s.kind,
                s.txKind,
                due,
                s.amountMinor,
                ccy.getOrElse(s.walletId, CurrencyCode.USD),
                due.isBefore(today),
                !due.isAfter(today.plusDays(s.remindDaysBefore.toLong))
              )
          }
        }
        .sortBy(_.due)
    }

  private def owned(owner: Subject, id: ScheduleId): IO[BudgetError, Schedule] =
    plans
      .schedules(owner)
      .flatMap(schedules => found(schedules.find(_.id == id), BudgetError.ScheduleNotFound(id)))

  /**
    * Records occurrence `s.nextIndex` and moves the schedule on, in one transaction. `auto` marks a
    * payment nobody confirmed, which waits for review.
    */
  private def record(
      schedule: Schedule,
      on: Option[LocalDate],
      amount: Option[Long],
      categories: List[Category],
      auto: Boolean
  ): IO[BudgetError, Transaction] =
    for {
      id          <- uuid
      now         <- Clock.instant
      (day, made) <-
        found(
          Drafts.payment(schedule, TransactionId.assume(id), on, amount, categories, auto, now),
          BudgetError.ScheduleFinished(schedule.id)
        )
      saved <- database.runOrRollback {
                 val already = BudgetError.AlreadyRecorded(schedule.id, day)
                 TransactionRepository.insertIfNew(made) match {
                   case None        => Left(already)
                   case Some(saved) =>
                     Either.cond(
                       PlanRepository
                         .advance(schedule.id, schedule.nextIndex, schedule.nextIndex + 1),
                       saved,
                       already
                     )
                 }
               }
    } yield saved

  /**
    * Records the next occurrence as a transaction (optionally on another date or for another
    * amount).
    */
  def pay(
      owner: Subject,
      id: ScheduleId,
      on: Option[LocalDate],
      amountMinor: Option[Long]
  ): IO[BudgetError, Transaction] =
    for {
      schedule    <- owned(owner, id)
      _           <- check(amountMinor.forall(_ > 0), BudgetError.Invalid("the amount must be positive"))
      categories  <- catalog.categories(owner)
      transaction <- record(schedule, on, amountMinor, categories, auto = false)
    } yield transaction

  def skip(owner: Subject, id: ScheduleId): IO[BudgetError, Option[LocalDate]] =
    for {
      schedule <- owned(owner, id)
      _        <- found(Periods.nextDue(schedule), BudgetError.ScheduleFinished(id))
      moved    <- database.runInTransaction(
                 PlanRepository.advance(schedule.id, schedule.nextIndex, schedule.nextIndex + 1)
               )
      _ <- check(moved, BudgetError.Invalid("the schedule changed meanwhile; retry"))
    } yield Periods.nextDue(schedule.advanced)

  /**
    * Records the auto-pay occurrences due on or before `asOf`, at most `MaxAutoPaid` at once; safe
    * to run repeatedly. More than that is only due when a daily schedule starts years ago.
    */
  def processDue(owner: Subject, asOf: LocalDate): UIO[Int] =
    (plans.schedules(owner) <&> catalog.categories(owner)).flatMap { (schedules, categories) =>
      ZIO
        .foldLeft(schedules.filter(s => s.active && s.autoPay))(0) { (before, s) =>
          // Pay one occurrence at a time from the latest state until nothing is due.
          def loop(schedule: Schedule, count: Int): UIO[Int] =
            Periods
              .nextDue(schedule)
              .filter(due => !due.isAfter(asOf) && count < MaxAutoPaid) match {
              case None    => ZIO.succeed(count)
              case Some(_) =>
                record(schedule, None, None, categories, auto = true).foldZIO(
                  _ => ZIO.succeed(count),
                  _ => loop(schedule.advanced, count + 1)
                )
            }
          loop(s, before)
        }
    }

  def subscriptionCost(
      owner: Subject,
      currency: CurrencyCode,
      asOf: LocalDate
  ): IO[BudgetError, SubscriptionCost] =
    (plans.schedules(owner) <&> loader.reference(owner, List(currency))).flatMap {
      (schedules, snapshot) =>
        val subs =
          schedules.filter(s =>
            s.active && s.kind == ScheduleKind.Subscription && s.txKind == TxKind.Expense && Periods
              .nextDue(s)
              .isDefined
          )
        ZIO.fromEither(
          subs
            .traverse { s =>
              val ccy = snapshot.walletsById.get(s.walletId).fold(currency)(_.currency)
              Reports.convert(snapshot.fx, Periods.monthlyCost(s).toLong, ccy, currency, asOf)
            }
            .map(ms => SubscriptionCost(currency, ms.sum, ms.sum * 12, subs.size))
        )
    }

  // ---- objectives ----

  def createObjective(owner: Subject, request: NewObjective): IO[BudgetError, Objective] =
    for {
      _         <- check(request.targetMinor > 0, BudgetError.Invalid("the target must be positive"))
      id        <- uuid
      now       <- Clock.instant
      objective <- plans.createObjective(
                     Objective(
                       ObjectiveId.assume(id),
                       owner,
                       request.kind,
                       request.name,
                       request.targetMinor,
                       request.currency,
                       request.dueDate,
                       request.counterparty,
                       archived = false,
                       now
                     )
                   )
    } yield objective

  def setObjectiveArchived(
      owner: Subject,
      id: ObjectiveId,
      archived: Boolean
  ): UIO[Option[Objective]] =
    plans.setObjectiveArchived(owner, id, archived)

  def objectives(owner: Subject): IO[BudgetError, List[ObjectiveProgress]] =
    for {
      saved    <- plans.objectives(owner)
      snapshot <- loader.reference(owner, saved.map(_.currency))
      linked   <- loader.linked(snapshot)
      progress <- ZIO.fromEither(saved.traverse { objective =>
                    val sums = linked.getOrElse(objective.id, Nil)
                    sums
                      .traverse(_.in(objective.currency, snapshot.fx))
                      .map(Reports.objective(objective, _, sums.map(_.count).sum.toInt))
                  })
    } yield progress

}

object PlanService {

  export moneystack.model.budget.PlanApi.*

  /**
    * Most payments that one call records; another call records the next ones. Each is a transaction
    * of its own in the database, and 1000 took longer than a request may take.
    */
  val MaxAutoPaid = 100

  val layer: URLayer[
    CommonDatabase & BudgetDataLoader & WalletRepository & CatalogRepository & PlanRepository,
    PlanService
  ] = ZLayer.derive[PlanService]

}
