package moneystack.service.budget

import java.time.LocalDate

import zio.*

import moneystack.http.request.budget.{
  NewBudget,
  NewObjective,
  NewRecurringTransaction,
  NewRejectedRecurringTransaction
}
import moneystack.http.response.budget.{
  BudgetView,
  PeriodSpend,
  PeriodTransactions,
  RecurringTransactionView,
  SubscriptionCost,
  UpcomingTransaction
}
import moneystack.model.{Frequency, Period}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.repository.budget.{
  BudgetAccountRepository,
  BudgetPlanRepository,
  CatalogRepository,
  TransactionRepository
}
import resourceserver.infra.CommonDatabase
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
    database: CommonDatabase,
    loader: BudgetDataLoader,
    budgetAccounts: BudgetAccountRepository,
    catalog: CatalogRepository,
    plans: BudgetPlanRepository
) {

  import BudgetPlanService.*

  // ---- budgets ----

  def createBudget(owner: Subject, newBudget: NewBudget): IO[BudgetError, Budget] =
    for {
      ownBudgetAccounts <- budgetAccounts.owned(owner)
      categories        <- catalog.categories(owner)
      len                = newBudget.periodLength.getOrElse(1)
      _                 <- check(newBudget.amountMinor > 0, BudgetError.Invalid("the amount must be positive"))
      _                 <- check(len >= 1 && len <= 366, BudgetError.Invalid("the period length must be 1-366"))
      _                 <- check(
             newBudget.recurrence != Recurrence.Custom || newBudget.endDate.isDefined,
             BudgetError.Invalid("a custom budget needs an end date")
           )
      _ <- check(
             newBudget.endDate.forall(!_.isBefore(newBudget.startDate)),
             BudgetError.Invalid("the end date is before the start")
           )
      _ <- ZIO.foreachDiscard(newBudget.budgetAccountIds.getOrElse(Nil))(budgetAccountId =>
             check(
               ownBudgetAccounts.exists(_.id == budgetAccountId),
               BudgetError.BudgetAccountNotFound(budgetAccountId)
             )
           )
      chosenCategoryIds =
        newBudget.categoryIds.getOrElse(Nil) ++ newBudget.excludedCategoryIds.getOrElse(
          Nil
        ) ++ newBudget.categoryLimits.getOrElse(Nil).map(_.categoryId)
      _ <-
        ZIO.foreachDiscard(chosenCategoryIds)(c =>
          check(categories.exists(_.id == c), BudgetError.CategoryNotFound(c))
        )
      _ <- check(
             newBudget.categoryLimits.getOrElse(Nil).forall(_.amountMinor > 0),
             BudgetError.Invalid("category limits must be positive")
           )
      id          <- newId
      now         <- Clock.instant
      savedBudget <- plans.createBudget(
                       Budget(
                         BudgetId.assume(id),
                         owner,
                         newBudget.name,
                         newBudget.amountMinor,
                         newBudget.currency,
                         newBudget.recurrence,
                         len,
                         newBudget.startDate,
                         newBudget.endDate,
                         newBudget.budgetAccountIds.getOrElse(Nil).distinct,
                         newBudget.categoryIds.getOrElse(Nil).distinct,
                         newBudget.excludedCategoryIds.getOrElse(Nil).distinct,
                         newBudget.income.getOrElse(false),
                         newBudget.rollover.getOrElse(false),
                         newBudget.categoryLimits.getOrElse(Nil).distinctBy(_.categoryId),
                         newBudget.pinned.getOrElse(false),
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
      plans.setPeriodNote(budgetId, start, text)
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
    periodOf(owner, budgetId, start) *> plans.setRolloverReset(budgetId, start, reset)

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
      transactions <- loader.newestFirst(entries.collect {
                        case (id, entry) if countedEntries(entry) => id
                      })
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
      transactions <- loader.newestFirst(entries.collect {
                        case (id, entry) if countedEntries(entry) => id
                      })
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
      newRecurringTransaction: NewRecurringTransaction
  ): IO[BudgetError, RecurringTransaction] =
    for {
      ownBudgetAccounts <- budgetAccounts.owned(owner)
      categories        <- catalog.categories(owner)
      payees            <- catalog.payees(owner)
      _                 <- check(
             ownBudgetAccounts.exists(_.id == newRecurringTransaction.budgetAccountId),
             BudgetError.BudgetAccountNotFound(newRecurringTransaction.budgetAccountId)
           )
      _ <- check(
             newRecurringTransaction.txKind != TransactionKind.Transfer,
             BudgetError.Invalid("recurring transactions record income or expenses")
           )
      _ <- check(
             newRecurringTransaction.amountMinor > 0,
             BudgetError.Invalid("the amount must be positive")
           )
      _ <- check(
             newRecurringTransaction.interval.forall(i => i >= 1 && i <= 366),
             BudgetError.Invalid("the interval must be 1-366")
           )
      _ <- check(
             newRecurringTransaction.maxOccurrences.forall(_ > 0),
             BudgetError.Invalid("max occurrences must be positive")
           )
      _ <- check(
             newRecurringTransaction.endDate.forall(!_.isBefore(newRecurringTransaction.startDate)),
             BudgetError.Invalid("the end date is before the start")
           )
      _ <- check(
             newRecurringTransaction.remindDaysBefore.forall(d => d >= 0 && d <= 60),
             BudgetError.Invalid("reminders are 0-60 days ahead")
           )
      _ <-
        ZIO.foreachDiscard(newRecurringTransaction.categoryId)(c =>
          check(
            categories.exists(x =>
              x.id == c && (x.kind == CategoryKind.Income) == (newRecurringTransaction.txKind == TransactionKind.Income)
            ),
            BudgetError.CategoryNotFound(c)
          )
        )
      _ <- ZIO.foreachDiscard(
             newRecurringTransaction.categoryId.flatMap(c => categories.find(_.id == c))
           )(c => ZIO.fromEither(TransactionDrafts.usable(c)))
      _ <- check(
             !newRecurringTransaction.lastDayOfMonth.contains(
               true
             ) || newRecurringTransaction.frequency == Frequency.Monthly || newRecurringTransaction.frequency == Frequency.Yearly,
             BudgetError.Invalid(
               "the last day of the month is for monthly and yearly recurring transactions"
             )
           )
      _ <- ZIO.foreachDiscard(newRecurringTransaction.payeeId)(p =>
             check(payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
           )
      pastTransactionIds = newRecurringTransaction.pastTransactionIds.getOrElse(Nil).distinct
      _                 <- check(
             pastTransactionIds.sizeIs <= RecurringTransactionSuggestions.MaxTransactions,
             BudgetError.Invalid(
               s"at most ${RecurringTransactionSuggestions.MaxTransactions} past transactions"
             )
           )
      id                        <- newId
      now                       <- Clock.instant
      savedRecurringTransaction <- plans.createRecurringTransaction(
                                     RecurringTransaction(
                                       RecurringTransactionId.assume(id),
                                       owner,
                                       newRecurringTransaction.kind,
                                       newRecurringTransaction.title,
                                       newRecurringTransaction.budgetAccountId,
                                       newRecurringTransaction.txKind,
                                       newRecurringTransaction.amountMinor,
                                       newRecurringTransaction.categoryId,
                                       newRecurringTransaction.payeeId,
                                       newRecurringTransaction.note,
                                       newRecurringTransaction.frequency,
                                       newRecurringTransaction.interval.getOrElse(1),
                                       newRecurringTransaction.startDate,
                                       newRecurringTransaction.endDate,
                                       newRecurringTransaction.maxOccurrences,
                                       newRecurringTransaction.autoPay.getOrElse(false),
                                       newRecurringTransaction.remindDaysBefore.getOrElse(3),
                                       0,
                                       active = true,
                                       now,
                                       newRecurringTransaction.lastDayOfMonth.getOrElse(false)
                                     ),
                                     pastTransactionIds
                                   )
    } yield savedRecurringTransaction

  def setRecurringTransactionActive(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId,
      active: Boolean
  ): UIO[Option[RecurringTransaction]] =
    plans.setRecurringTransactionActive(owner, recurringTransactionId, active)

  /**
    * Moves the next payment only, to a day between the ones around it; `None` puts it back on its
    * own day.
    */
  def moveNext(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId,
      to: Option[LocalDate]
  ): IO[BudgetError, RecurringTransaction] =
    for {
      recurringTransaction <- ownedRecurringTransaction(owner, recurringTransactionId)
      _                    <- found(
             Periods.nextDue(recurringTransaction),
             BudgetError.RecurringTransactionFinished(recurringTransactionId)
           )
      _ <- check(
             to.forall(Periods.canMoveTo(recurringTransaction, _)),
             BudgetError.Invalid("the date must be between the previous payment and the one after")
           )
      movedRecurringTransaction <-
        plans
          .moveNext(owner, recurringTransactionId, recurringTransaction.nextIndex, to)
          .someOrFail(BudgetError.Invalid("the recurring transaction changed meanwhile; retry"))
    } yield movedRecurringTransaction

  def recurringTransactions(owner: Subject): UIO[List[RecurringTransactionView]] =
    plans
      .recurringTransactions(owner)
      .map(
        _.map(s => RecurringTransactionView(s, Periods.nextDue(s), Periods.monthlyCost(s).toLong))
      )

  /**
    * Unpaid occurrences up to `days` ahead, plus anything overdue.
    */
  def upcoming(owner: Subject, today: LocalDate, days: Int): UIO[List[UpcomingTransaction]] =
    (plans.recurringTransactions(owner) <&> budgetAccounts.owned(owner)).map {
      (recurringTransactions, ownBudgetAccounts) =>
        val ccy = ownBudgetAccounts.map(a => a.id -> a.currency).toMap
        recurringTransactions
          .flatMap { s =>
            Periods.occurrences(s, LocalDate.MIN, today.plusDays(days.toLong.max(0))).take(366).map {
              (_, due) =>
                UpcomingTransaction(
                  s.id,
                  s.title,
                  s.kind,
                  s.txKind,
                  due,
                  s.amountMinor,
                  ccy.getOrElse(s.budgetAccountId, CurrencyCode.USD),
                  due.isBefore(today),
                  !due.isAfter(today.plusDays(s.remindDaysBefore.toLong))
                )
            }
          }
          .sortBy(_.due)
    }

  /**
    * Payments and income of the last two years that keep coming back and are no recurring
    * transaction yet, the most frequent first.
    */
  def recurringTransactionSuggestions(
      owner: Subject,
      today: LocalDate,
      limit: Int
  ): UIO[List[RecurringTransactionSuggestion]] =
    for {
      ownBudgetAccounts         <- budgetAccounts.owned(owner).map(_.filterNot(_.archived))
      repeatedTransactionGroups <- plans.repeatedTransactionGroups(
                                     owner,
                                     ownBudgetAccounts.map(_.id),
                                     today.minusMonths(
                                       RecurringTransactionSuggestions.MonthsBack
                                     ),
                                     today
                                   )
    } yield RecurringTransactionSuggestions
      .from(repeatedTransactionGroups, ownBudgetAccounts.map(a => a.id -> a.currency).toMap, today)
      .take(limit)

  /**
    * Doesn't suggest it again, nor what is like it.
    */
  def rejectRecurringTransaction(
      owner: Subject,
      newRejectedRecurringTransaction: NewRejectedRecurringTransaction
  ): IO[BudgetError, RejectedRecurringTransaction] = {
    import newRejectedRecurringTransaction.*
    for {
      ownBudgetAccounts <- budgetAccounts.owned(owner)
      payees            <- catalog.payees(owner)
      _                 <- check(
             ownBudgetAccounts.exists(_.id == budgetAccountId),
             BudgetError.BudgetAccountNotFound(budgetAccountId)
           )
      _ <- ZIO.foreachDiscard(payeeId)(p =>
             check(payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
           )
      _ <- check(
             txKind != TransactionKind.Transfer,
             BudgetError.Invalid("recurring transactions record income or expenses")
           )
      _                            <- check(amountMinor > 0, BudgetError.Invalid("the amount must be positive"))
      id                           <- newId
      now                          <- Clock.instant
      rejectedRecurringTransaction <- plans.rejectRecurringTransaction(
                                        RejectedRecurringTransaction(
                                          RejectedRecurringTransactionId.assume(id),
                                          owner,
                                          budgetAccountId,
                                          txKind,
                                          payeeId,
                                          title,
                                          amountMinor,
                                          now
                                        )
                                      )
    } yield rejectedRecurringTransaction
  }

  def rejectedRecurringTransactions(owner: Subject): UIO[List[RejectedRecurringTransaction]] =
    plans.rejectedRecurringTransactions(owner, MaxRejectedRecurringTransactions)

  /**
    * Lets it be suggested again.
    */
  def restoreRejectedRecurringTransaction(
      owner: Subject,
      rejectedRecurringTransactionId: RejectedRecurringTransactionId
  ): IO[BudgetError, Unit] =
    plans
      .restoreRejectedRecurringTransaction(owner, rejectedRecurringTransactionId)
      .flatMap(
        check(_, BudgetError.RejectedRecurringTransactionNotFound(rejectedRecurringTransactionId))
      )

  private def ownedRecurringTransaction(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId
  ): IO[BudgetError, RecurringTransaction] =
    plans
      .recurringTransactions(owner)
      .flatMap(recurringTransactions =>
        found(
          recurringTransactions.find(_.id == recurringTransactionId),
          BudgetError.RecurringTransactionNotFound(recurringTransactionId)
        )
      )

  /**
    * Records occurrence `recurringTransaction.nextIndex` and moves the recurring transaction on, in
    * one transaction. The recurring transaction comes first, as in [[processDue]]: in the other
    * order the two could deadlock.
    */
  private def recordPayment(
      recurringTransaction: RecurringTransaction,
      on: Option[LocalDate],
      amount: Option[Long],
      categories: List[Category]
  ): IO[BudgetError, Transaction] =
    for {
      id          <- newId
      now         <- Clock.instant
      (day, made) <-
        found(
          TransactionDrafts
            .payment(
              recurringTransaction,
              TransactionId.assume(id),
              on,
              amount,
              categories,
              auto = false,
              now
            ),
          BudgetError.RecurringTransactionFinished(recurringTransaction.id)
        )
      savedTransaction <- database.transactOrRollback {
                            val moved = BudgetPlanRepository
                              .advance(
                                recurringTransaction.id,
                                recurringTransaction.nextIndex,
                                recurringTransaction.nextIndex + 1
                              )
                            Option
                              .when(moved)(made)
                              .flatMap(TransactionRepository.insertIfNew)
                              .toRight(BudgetError.AlreadyRecorded(recurringTransaction.id, day))
                          }
    } yield savedTransaction

  /**
    * Records the next occurrence as a transaction (optionally on another date or for another
    * amount).
    */
  def pay(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId,
      on: Option[LocalDate],
      amountMinor: Option[Long]
  ): IO[BudgetError, Transaction] =
    for {
      recurringTransaction <- ownedRecurringTransaction(owner, recurringTransactionId)
      _                    <- check(amountMinor.forall(_ > 0), BudgetError.Invalid("the amount must be positive"))
      categories           <- catalog.categories(owner)
      transaction          <- recordPayment(recurringTransaction, on, amountMinor, categories)
    } yield transaction

  def skip(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId
  ): IO[BudgetError, Option[LocalDate]] =
    for {
      recurringTransaction <- ownedRecurringTransaction(owner, recurringTransactionId)
      _                    <- found(
             Periods.nextDue(recurringTransaction),
             BudgetError.RecurringTransactionFinished(recurringTransactionId)
           )
      moved <- database.transact(
                 BudgetPlanRepository.advance(
                   recurringTransaction.id,
                   recurringTransaction.nextIndex,
                   recurringTransaction.nextIndex + 1
                 )
               )
      _ <- check(moved, BudgetError.Invalid("the recurring transaction changed meanwhile; retry"))
    } yield Periods.nextDue(recurringTransaction.advanced)

  /**
    * Records the auto-pay occurrences due on or before `asOf`, at most `MaxAutoPaid` at once; safe
    * to run repeatedly. More than that is only due when a daily recurring transaction starts years
    * ago.
    *
    * All of them in one transaction with a few statements, so that a slow database does not need
    * longer than a request may take. A recurring transaction that another request has moved on is
    * left to it.
    */
  def processDue(owner: Subject, asOf: LocalDate): UIO[Int] =
    (plans.recurringTransactions(owner) <&> catalog.categories(owner)).flatMap {
      (recurringTransactions, categories) =>
        // Each recurring transaction once for every occurrence that is due, as it is when that one is the next
        val dueRecurringTransactions = recurringTransactions.iterator
          .filter(_.autoPay)
          .flatMap(recurringTransaction =>
            Iterator
              .iterate(recurringTransaction)(_.advanced)
              .takeWhile(Periods.nextDue(_).exists(!_.isAfter(asOf)))
          )
          .take(MaxAutoPaid)
          .toList
        val steps = dueRecurringTransactions
          .groupMap(_.id)(_.nextIndex)
          .map((recurringTransactionId, indices) =>
            (recurringTransactionId, indices.min, indices.max + 1)
          )
          .toList
        for {
          now      <- Clock.instant
          payments <-
            ZIO.foreach(dueRecurringTransactions)(recurringTransaction =>
              newId.map(id =>
                TransactionDrafts
                  .payment(
                    recurringTransaction,
                    TransactionId.assume(id),
                    None,
                    None,
                    categories,
                    auto = true,
                    now
                  )
                  .map((_, payment) => recurringTransaction.id -> payment)
              )
            )
          paymentCount <- if (steps.isEmpty) ZIO.succeed(0)
                          else
                            database.transact {
                              val movedRecurringTransactionIds =
                                BudgetPlanRepository.advanceAll(steps)
                              TransactionRepository.insertPayments(
                                payments.flatten.collect {
                                  case (recurringTransactionId, payment)
                                      if movedRecurringTransactionIds(recurringTransactionId) =>
                                    payment
                                }
                              )
                            }
        } yield paymentCount
    }

  /**
    * What the user's subscriptions cost, and with `loanPayments` their loans too: the first payment
    * of each loan counts.
    */
  def subscriptionCost(
      owner: Subject,
      currency: CurrencyCode,
      asOf: LocalDate,
      loanPayments: Option[List[CalendarLoanPayment]] = None
  ): IO[BudgetError, SubscriptionCost] = {
    val nextOfEachLoan =
      loanPayments.map(_.groupBy(_.liabilityId).values.map(_.minBy(_.due)).toList)
    val loanCurrencies = nextOfEachLoan.toList.flatten.map(_.currency).distinct
    (plans.recurringTransactions(owner) <&> loader.loadSnapshot(
      owner,
      currency :: loanCurrencies,
      Period(asOf, asOf)
    ))
      .flatMap { (recurringTransactions, budgetSnapshot) =>
        val subs =
          recurringTransactions.filter(s =>
            s.active && s.kind == RecurringTransactionKind.Subscription && s.txKind == TransactionKind.Expense && Periods
              .nextDue(s)
              .isDefined
          )
        def converted(amountMinor: Long, from: CurrencyCode) =
          Reports.convert(budgetSnapshot.fx, amountMinor, from, currency, asOf)
        ZIO.fromEither(
          for {
            subscriptionCosts <- subs.traverse(s =>
                                   converted(
                                     Periods.monthlyCost(s).toLong,
                                     budgetSnapshot.budgetAccountsById
                                       .get(s.budgetAccountId)
                                       .fold(currency)(_.currency)
                                   )
                                 )
            loanCosts <-
              nextOfEachLoan.traverse(
                _.traverse(loanPayment => converted(loanPayment.amountMinor, loanPayment.currency))
              )
          } yield SubscriptionCost(
            currency,
            subscriptionCosts.sum,
            subscriptionCosts.sum * 12,
            subs.size,
            loanCosts.map(_.sum)
          )
        )
      }
  }

  // ---- objectives ----

  def createObjective(owner: Subject, newObjective: NewObjective): IO[BudgetError, Objective] =
    for {
      _         <- check(newObjective.targetMinor > 0, BudgetError.Invalid("the target must be positive"))
      id        <- newId
      now       <- Clock.instant
      objective <- plans.createObjective(
                     Objective(
                       ObjectiveId.assume(id),
                       owner,
                       newObjective.kind,
                       newObjective.name,
                       newObjective.targetMinor,
                       newObjective.currency,
                       newObjective.dueDate,
                       newObjective.counterparty,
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
    CommonDatabase & BudgetDataLoader & BudgetAccountRepository & CatalogRepository &
      BudgetPlanRepository,
    BudgetPlanService
  ] = ZLayer.derive[BudgetPlanService]

}
