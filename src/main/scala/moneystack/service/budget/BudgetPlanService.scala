package moneystack.service.budget

import java.time.LocalDate

import zio.*

import moneystack.http.request.budget.{
  CreateBudgetRequest,
  CreateObjectiveRequest,
  CreateRecurringTransactionRequest,
  CreateRejectedRecurringTransactionRequest
}
import moneystack.http.response.budget.{
  BudgetView,
  PeriodSpend,
  PeriodTransactions,
  RecurringTransactionView,
  SubscriptionCost,
  UpcomingTransaction
}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.model.Period
import moneystack.repository.budget.{
  BudgetAccountRepository,
  BudgetPlanRepository,
  CatalogRepository
}
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import BudgetChecks.*

/**
  * Looking ahead: budgets with period status, recurring transactions (subscriptions, bills,
  * instalments, repeating items) with upcoming occurrences and payment, and objectives (savings
  * goals, money lent or borrowed). The reports themselves are the shared pure functions in
  * `Reports` and `Periods`.
  */
final class BudgetPlanService(
    database: UserDatabase,
    loader: BudgetDataLoader,
    budgetAccounts: BudgetAccountRepository,
    catalog: CatalogRepository,
    plans: BudgetPlanRepository
) {

  import BudgetPlanService.*

  private val recurring =
    RecurringTransactionService(database, loader, budgetAccounts, catalog, plans)

  // ---- budgets ----

  def createBudget(
      owner: Subject,
      createBudgetRequest: CreateBudgetRequest
  ): IO[BudgetError, Budget] =
    for {
      ownBudgetAccounts <- budgetAccounts.owned(owner)
      categories        <- catalog.categories(owner)
      len                = createBudgetRequest.periodLength.getOrElse(1)
      _                 <- check(
             createBudgetRequest.amountMinor > 0,
             BudgetError.Invalid("the amount must be positive")
           )
      _ <- check(len >= 1 && len <= 366, BudgetError.Invalid("the period length must be 1-366"))
      _ <-
        check(
          createBudgetRequest.recurrence != Recurrence.Custom || createBudgetRequest.endDate.isDefined,
          BudgetError.Invalid("a custom budget needs an end date")
        )
      _ <- check(
             createBudgetRequest.endDate.forall(!_.isBefore(createBudgetRequest.startDate)),
             BudgetError.Invalid("the end date is before the start")
           )
      _ <- ZIO.foreachDiscard(createBudgetRequest.budgetAccountIds.getOrElse(Nil))(
             budgetAccountId =>
               check(
                 ownBudgetAccounts.exists(_.id == budgetAccountId),
                 BudgetError.BudgetAccountNotFound(budgetAccountId)
               )
           )
      chosenCategoryIds =
        createBudgetRequest.categoryIds.getOrElse(Nil) ++ createBudgetRequest.excludedCategoryIds
          .getOrElse(
            Nil
          ) ++ createBudgetRequest.categoryLimits.getOrElse(Nil).map(_.categoryId)
      _ <-
        ZIO.foreachDiscard(chosenCategoryIds)(c =>
          check(categories.exists(_.id == c), BudgetError.CategoryNotFound(c))
        )
      _ <- check(
             createBudgetRequest.categoryLimits.getOrElse(Nil).forall(_.amountMinor > 0),
             BudgetError.Invalid("category limits must be positive")
           )
      id          <- newId
      now         <- Clock.instant
      savedBudget <- plans.createBudget(
                       Budget(
                         BudgetId.assume(id),
                         owner,
                         createBudgetRequest.name,
                         createBudgetRequest.amountMinor,
                         createBudgetRequest.currency,
                         createBudgetRequest.recurrence,
                         len,
                         createBudgetRequest.startDate,
                         createBudgetRequest.endDate,
                         createBudgetRequest.budgetAccountIds.getOrElse(Nil).distinct,
                         createBudgetRequest.categoryIds.getOrElse(Nil).distinct,
                         createBudgetRequest.excludedCategoryIds.getOrElse(Nil).distinct,
                         createBudgetRequest.income.getOrElse(false),
                         createBudgetRequest.rollover.getOrElse(false),
                         createBudgetRequest.categoryLimits.getOrElse(Nil).distinctBy(_.categoryId),
                         createBudgetRequest.pinned.getOrElse(false),
                         archived = false,
                         now
                       )
                     )
    } yield savedBudget

  def deleteBudget(owner: Subject, budgetId: BudgetId): IO[BudgetError, Unit] =
    plans
      .deleteBudget(owner, budgetId)
      .flatMap(deleted => check(deleted, BudgetError.BudgetNotFound(budgetId)))

  /**
    * Every unarchived budget with its current period; budgets not running on `asOf` have no status.
    */
  def budgets(owner: Subject, asOf: LocalDate): IO[BudgetError, List[BudgetView]] =
    (plans.budgets(owner).map(_.filterNot(_.archived)) <&> plans.periodMarks(owner) <&> plans
      .recurringTransactions(owner)).flatMap { (ownBudgets, marks, recurringTransactions) =>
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
        budgetSnapshot <-
          loader.loadSnapshot(owner, ownBudgets.map(_.currency), span.getOrElse(Period(asOf, asOf)))
        paid <- span.fold(ZIO.succeed(Set.empty))(loader.paidOccurrences(budgetSnapshot, _))
        // Of each day, because a budget's pace looks at a part of its earlier periods
        byCurrency <- ZIO
                        .foreach(ownBudgets.map(_.currency).distinct)(c =>
                          span
                            .fold(ZIO.succeed(Nil))(
                              loader.entries(budgetSnapshot, _, c, EntryGroups(EntryDays.Each))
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
                      recurringTransactions,
                      paid,
                      p,
                      budgetSnapshot.categories,
                      budgetSnapshot.budgetAccountsById,
                      budgetSnapshot.fx
                    )
                )
                .map { planned =>
                  val marks = byStart.getOrElse(b.id, Map.empty)
                  BudgetView(
                    b,
                    Reports
                      .status(
                        b,
                        byCurrency(b.currency),
                        budgetSnapshot.categories,
                        asOf,
                        marks,
                        planned
                      )
                  )
                }
            }
          )
      } yield views
    }

  private def budget(owner: Subject, budgetId: BudgetId): IO[BudgetError, Budget] =
    plans
      .budgets(owner)
      .flatMap(budgets =>
        found(budgets.find(_.id == budgetId), BudgetError.BudgetNotFound(budgetId))
      )

  /**
    * The budget, if `owner` has it and `start` begins one of its periods.
    */
  private def periodOf(
      owner: Subject,
      budgetId: BudgetId,
      start: LocalDate
  ): IO[BudgetError, Budget] =
    budget(owner, budgetId).tap(b =>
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
      budgetId: BudgetId,
      start: LocalDate,
      note: Option[String]
  ): IO[BudgetError, BudgetPeriodMark] = {
    val text = note.map(_.trim).filter(_.nonEmpty)
    periodOf(owner, budgetId, start) *>
      check(
        text.forall(_.length <= 2000),
        BudgetError.Invalid("a note is at most 2000 characters")
      ) *>
      plans.setPeriodNote(owner, budgetId, start, text)
  }

  /**
    * With `reset`, that period starts without the previous one's rollover.
    */
  def setRolloverReset(
      owner: Subject,
      budgetId: BudgetId,
      start: LocalDate,
      reset: Boolean
  ): IO[BudgetError, BudgetPeriodMark] =
    periodOf(owner, budgetId, start) *> plans.setRolloverReset(owner, budgetId, start, reset)

  def budgetHistory(
      owner: Subject,
      budgetId: BudgetId,
      asOf: LocalDate,
      periods: Int
  ): IO[BudgetError, List[PeriodSpend]] =
    for {
      currentBudget             <- budget(owner, budgetId)
      count                      = periods.max(1).min(60)
      (budgetSnapshot, entries) <- spending(owner, currentBudget, asOf, count)
    } yield Reports
      .history(currentBudget, entries, budgetSnapshot.categories, asOf, count)
      .map((p, s) => PeriodSpend(p, s, currentBudget.amountMinor))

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
    val span =
      periods.headOption.zip(periods.lastOption).map((first, last) => Period(first.from, last.to))
    loader
      .loadSnapshot(owner, List(budget.currency), span.getOrElse(Period(asOf, asOf)))
      .flatMap(budgetSnapshot =>
        span
          .fold(ZIO.succeed(Nil))(
            loader.entries(
              budgetSnapshot,
              _,
              budget.currency,
              EntryGroups(EntryDays.From(periods.map(_.from)))
            )
          )
          .map(budgetSnapshot -> _)
      )
  }

  /**
    * Last and mean spending over up to `periods` (1-12) periods before the one containing `asOf`.
    */
  def budgetAverages(
      owner: Subject,
      budgetId: BudgetId,
      asOf: LocalDate,
      periods: Int
  ): IO[BudgetError, BudgetAverages] = {
    val count = periods.max(1).min(MaxAveragePeriods)
    for {
      currentBudget             <- budget(owner, budgetId)
      (budgetSnapshot, entries) <- spending(owner, currentBudget, asOf, count + 1)
    } yield Reports.averages(currentBudget, entries, budgetSnapshot.categories, asOf, count)
  }

  /**
    * Every transaction the budget counts in its period containing `asOf`, newest first.
    */
  def budgetTransactions(
      owner: Subject,
      budgetId: BudgetId,
      asOf: LocalDate
  ): IO[BudgetError, PeriodTransactions] =
    for {
      currentBudget <- budget(owner, budgetId)
      p             <-
        found(
          Periods.periodOf(currentBudget, asOf),
          BudgetError.Invalid(s"the budget isn't running on $asOf")
        )
      budgetSnapshot <- loader.loadSnapshot(owner, List(currentBudget.currency), p)
      entries        <- loader.entriesByTransaction(budgetSnapshot, p, currentBudget.currency)
      countedEntries  =
        Reports
          .counted(currentBudget, entries.map((_, entry) => entry), p, budgetSnapshot.categories)
          .toSet
      transactions <- loader.newestFirst(
                        owner,
                        entries.collect {
                          case (id, entry) if countedEntries(entry) => id
                        }
                      )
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
      budgets        <- plans.budgets(owner)
      budgetSnapshot <- loader.loadSnapshot(owner, List(currency), period)
      // Of each day, because a budget covers only the days it runs
      entries <- loader.entries(budgetSnapshot, period, currency, EntryGroups(EntryDays.Each))
    } yield Reports.unbudgeted(budgets, entries, period, budgetSnapshot.categories)

  /**
    * The transactions behind [[unbudgeted]], newest first.
    */
  def unbudgetedTransactions(
      owner: Subject,
      period: Period,
      currency: CurrencyCode
  ): IO[BudgetError, PeriodTransactions] =
    for {
      budgets        <- plans.budgets(owner)
      budgetSnapshot <- loader.loadSnapshot(owner, List(currency), period)
      entries        <- loader.entriesByTransaction(budgetSnapshot, period, currency)
      countedEntries  =
        Reports
          .unbudgetedEntries(
            budgets,
            entries.map((_, entry) => entry),
            period,
            budgetSnapshot.categories
          )
          .toSet
      transactions <- loader.newestFirst(
                        owner,
                        entries.collect {
                          case (id, entry) if countedEntries(entry) => id
                        }
                      )
    } yield PeriodTransactions(period, transactions)

  /**
    * `owner`'s unarchived accounts day by day: what happened, what is planned, and the balance that
    * leaves. `loanPayments` are those of the user's loans, when they asked for them.
    */
  def calendar(
      owner: Subject,
      period: Period,
      today: LocalDate,
      currency: CurrencyCode,
      loanPayments: List[CalendarLoanPayment] = Nil
  ): IO[BudgetError, BudgetCalendar] =
    for {
      _ <- check(
             period.days <= Calendars.MaxDays,
             BudgetError.Invalid(s"a calendar has at most ${Calendars.MaxDays} days")
           )
      ownBudgetAccounts     <- budgetAccounts.owned(owner).map(_.filterNot(_.archived))
      recurringTransactions <- plans.recurringTransactions(owner)
      budgetSnapshot        <-
        loader.loadSnapshot(owner, currency :: loanPayments.map(_.currency).distinct, period)
      only   = Some(ownBudgetAccounts.map(_.id))
      moves <- loader.balanceChangesByDay(
                 owner,
                 ownBudgetAccounts,
                 if (period.from.isBefore(today)) period.from else today,
                 period.to
               )
      entries        <- loader.entries(budgetSnapshot, period, currency, EntryGroups(EntryDays.Each), only)
      count          <- loader.transactionCounts(budgetSnapshot, period, only)
      budgetCalendar <- ZIO.fromEither(
                          Calendars.build(
                            ownBudgetAccounts,
                            moves,
                            recurringTransactions,
                            entries,
                            count,
                            period,
                            today,
                            budgetSnapshot.fx,
                            currency,
                            loanPayments
                          )
                        )
    } yield budgetCalendar

  // ---- recurring transactions ----

  def createRecurringTransaction(
      owner: Subject,
      createRecurringTransactionRequest: CreateRecurringTransactionRequest
  ): IO[BudgetError, RecurringTransaction] =
    recurring.createRecurringTransaction(owner, createRecurringTransactionRequest)

  def setRecurringTransactionActive(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId,
      active: Boolean
  ): UIO[Option[RecurringTransaction]] =
    recurring.setRecurringTransactionActive(owner, recurringTransactionId, active)

  def moveNext(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId,
      to: Option[LocalDate]
  ): IO[BudgetError, RecurringTransaction] =
    recurring.moveNext(owner, recurringTransactionId, to)

  def recurringTransactions(owner: Subject): UIO[List[RecurringTransactionView]] =
    recurring.recurringTransactions(owner)

  def upcoming(owner: Subject, today: LocalDate, days: Int): UIO[List[UpcomingTransaction]] =
    recurring.upcoming(owner, today, days)

  def recurringTransactionSuggestions(
      owner: Subject,
      today: LocalDate,
      limit: Int
  ): UIO[List[RecurringTransactionSuggestion]] =
    recurring.recurringTransactionSuggestions(owner, today, limit)

  def rejectRecurringTransaction(
      owner: Subject,
      createRejectedRecurringTransactionRequest: CreateRejectedRecurringTransactionRequest
  ): IO[BudgetError, RejectedRecurringTransaction] =
    recurring.rejectRecurringTransaction(owner, createRejectedRecurringTransactionRequest)

  def rejectedRecurringTransactions(owner: Subject): UIO[List[RejectedRecurringTransaction]] =
    recurring.rejectedRecurringTransactions(owner)

  def restoreRejectedRecurringTransaction(
      owner: Subject,
      rejectedRecurringTransactionId: RejectedRecurringTransactionId
  ): IO[BudgetError, Unit] =
    recurring.restoreRejectedRecurringTransaction(owner, rejectedRecurringTransactionId)

  def pay(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId,
      on: Option[LocalDate],
      amountMinor: Option[Long]
  ): IO[BudgetError, Transaction] =
    recurring.pay(owner, recurringTransactionId, on, amountMinor)

  def skip(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId
  ): IO[BudgetError, Option[LocalDate]] =
    recurring.skip(owner, recurringTransactionId)

  def processDue(owner: Subject, asOf: LocalDate): UIO[Int] =
    recurring.processDue(owner, asOf)

  def subscriptionCost(
      owner: Subject,
      currency: CurrencyCode,
      asOf: LocalDate,
      loanPayments: Option[List[CalendarLoanPayment]] = None
  ): IO[BudgetError, SubscriptionCost] =
    recurring.subscriptionCost(owner, currency, asOf, loanPayments)

  // ---- objectives ----

  def createObjective(
      owner: Subject,
      createObjectiveRequest: CreateObjectiveRequest
  ): IO[BudgetError, Objective] =
    for {
      _ <- check(
             createObjectiveRequest.targetMinor > 0,
             BudgetError.Invalid("the target must be positive")
           )
      id        <- newId
      now       <- Clock.instant
      objective <- plans.createObjective(
                     Objective(
                       ObjectiveId.assume(id),
                       owner,
                       createObjectiveRequest.kind,
                       createObjectiveRequest.name,
                       createObjectiveRequest.targetMinor,
                       createObjectiveRequest.currency,
                       createObjectiveRequest.dueDate,
                       createObjectiveRequest.counterparty,
                       archived = false,
                       now
                     )
                   )
    } yield objective

  def setObjectiveArchived(
      owner: Subject,
      objectiveId: ObjectiveId,
      archived: Boolean
  ): UIO[Option[Objective]] =
    plans.setObjectiveArchived(owner, objectiveId, archived)

  def objectives(owner: Subject): IO[BudgetError, List[ObjectiveProgress]] =
    for {
      savedObjectives     <- plans.objectives(owner)
      (linked, fxTable)   <- loader.objectiveSums(owner, savedObjectives.map(_.currency))
      objectiveProgresses <- ZIO.fromEither(savedObjectives.traverse { objective =>
                               val sums = linked.getOrElse(objective.id, Nil)
                               sums
                                 .traverse(_.convertedTo(objective.currency, fxTable))
                                 .map(Reports.objective(objective, _, sums.map(_.count).sum.toInt))
                             })
    } yield objectiveProgresses

}

object BudgetPlanService {

  /**
    * Most periods [[BudgetPlanService.budgetAverages]] looks back over.
    */
  val MaxAveragePeriods = 12

  /**
    * The most rejected suggestions listed.
    */
  val MaxRejectedRecurringTransactions = 500

  /**
    * Most payments that one call records; another call records the next ones. Each is a transaction
    * of its own in the database, and 1000 took longer than a request may take.
    */
  val MaxAutoPaid = 100

  val layer: URLayer[
    UserDatabase & BudgetDataLoader & BudgetAccountRepository & CatalogRepository &
      BudgetPlanRepository,
    BudgetPlanService
  ] = ZLayer.derive[BudgetPlanService]

}
