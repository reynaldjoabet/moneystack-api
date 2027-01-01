package moneystack.service.budget

import java.time.LocalDate

import zio.*

import moneystack.http.request.budget.{
  CreateRecurringTransactionRequest,
  CreateRejectedRecurringTransactionRequest
}
import moneystack.http.response.budget.{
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
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import BudgetChecks.*

/**
  * Recurring transactions (subscriptions, bills, instalments, repeating items): creation,
  * suggestions/rejections, upcoming occurrences, manual payment/skip/reschedule, auto-pay
  * processing, and subscription cost.
  */
private[budget] final class RecurringTransactionService(
    database: UserDatabase,
    loader: BudgetDataLoader,
    budgetAccounts: BudgetAccountRepository,
    catalog: CatalogRepository,
    plans: BudgetPlanRepository
) {

  import BudgetPlanService.*

  def createRecurringTransaction(
      owner: Subject,
      createRecurringTransactionRequest: CreateRecurringTransactionRequest
  ): IO[BudgetError, RecurringTransaction] =
    for {
      ownBudgetAccounts <- budgetAccounts.owned(owner)
      categories        <- catalog.categories(owner)
      payees            <- catalog.payees(owner)
      _                 <- check(
             ownBudgetAccounts.exists(_.id == createRecurringTransactionRequest.budgetAccountId),
             BudgetError.BudgetAccountNotFound(createRecurringTransactionRequest.budgetAccountId)
           )
      _ <- check(
             createRecurringTransactionRequest.txKind != TransactionKind.Transfer,
             BudgetError.Invalid("recurring transactions record income or expenses")
           )
      _ <- check(
             createRecurringTransactionRequest.amountMinor > 0,
             BudgetError.Invalid("the amount must be positive")
           )
      _ <- check(
             createRecurringTransactionRequest.interval.forall(i => i >= 1 && i <= 366),
             BudgetError.Invalid("the interval must be 1-366")
           )
      _ <- check(
             createRecurringTransactionRequest.maxOccurrences.forall(_ > 0),
             BudgetError.Invalid("max occurrences must be positive")
           )
      _ <- check(
             createRecurringTransactionRequest.endDate.forall(
               !_.isBefore(createRecurringTransactionRequest.startDate)
             ),
             BudgetError.Invalid("the end date is before the start")
           )
      _ <- check(
             createRecurringTransactionRequest.remindDaysBefore.forall(d => d >= 0 && d <= 60),
             BudgetError.Invalid("reminders are 0-60 days ahead")
           )
      _ <-
        ZIO.foreachDiscard(createRecurringTransactionRequest.categoryId)(c =>
          check(
            categories.exists(x =>
              x.id == c && (x.kind == CategoryKind.Income) == (createRecurringTransactionRequest.txKind == TransactionKind.Income)
            ),
            BudgetError.CategoryNotFound(c)
          )
        )
      _ <- ZIO.foreachDiscard(
             createRecurringTransactionRequest.categoryId.flatMap(c => categories.find(_.id == c))
           )(c => ZIO.fromEither(TransactionDrafts.usable(c)))
      _ <- check(
             !createRecurringTransactionRequest.lastDayOfMonth.contains(
               true
             ) || createRecurringTransactionRequest.frequency == Frequency.Monthly || createRecurringTransactionRequest.frequency == Frequency.Yearly,
             BudgetError.Invalid(
               "the last day of the month is for monthly and yearly recurring transactions"
             )
           )
      _ <- ZIO.foreachDiscard(createRecurringTransactionRequest.payeeId)(p =>
             check(payees.exists(_.id == p), BudgetError.PayeeNotFound(p))
           )
      pastTransactionIds =
        createRecurringTransactionRequest.pastTransactionIds.getOrElse(Nil).distinct
      _ <- check(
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
                                       createRecurringTransactionRequest.kind,
                                       createRecurringTransactionRequest.title,
                                       createRecurringTransactionRequest.budgetAccountId,
                                       createRecurringTransactionRequest.txKind,
                                       createRecurringTransactionRequest.amountMinor,
                                       createRecurringTransactionRequest.categoryId,
                                       createRecurringTransactionRequest.payeeId,
                                       createRecurringTransactionRequest.note,
                                       createRecurringTransactionRequest.frequency,
                                       createRecurringTransactionRequest.interval.getOrElse(1),
                                       createRecurringTransactionRequest.startDate,
                                       createRecurringTransactionRequest.endDate,
                                       createRecurringTransactionRequest.maxOccurrences,
                                       createRecurringTransactionRequest.autoPay.getOrElse(false),
                                       createRecurringTransactionRequest.remindDaysBefore.getOrElse(
                                         3
                                       ),
                                       0,
                                       active = true,
                                       now,
                                       createRecurringTransactionRequest.lastDayOfMonth.getOrElse(
                                         false
                                       )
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

  def rejectRecurringTransaction(
      owner: Subject,
      createRejectedRecurringTransactionRequest: CreateRejectedRecurringTransactionRequest
  ): IO[BudgetError, RejectedRecurringTransaction] = {
    import createRejectedRecurringTransactionRequest.*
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
      savedTransaction <- database.transactOrRollbackAs(recurringTransaction.ownerId) {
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
      moved <- database.transactAs(owner)(
                 BudgetPlanRepository.advance(
                   recurringTransaction.id,
                   recurringTransaction.nextIndex,
                   recurringTransaction.nextIndex + 1
                 )
               )
      _ <- check(moved, BudgetError.Invalid("the recurring transaction changed meanwhile; retry"))
    } yield Periods.nextDue(recurringTransaction.advanced)

  def processDue(owner: Subject, asOf: LocalDate): UIO[Int] =
    (plans.recurringTransactions(owner) <&> catalog.categories(owner)).flatMap {
      (recurringTransactions, categories) =>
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
                            database.transactAs(owner) {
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

}
