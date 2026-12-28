package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.{Frequency, Period}
import moneystack.model.money.CurrencyCode
import moneystack.model.text.{FreeText, Title}

/**
  * The request and response shapes of the planning routes (budgets, recurring transactions,
  * objectives).
  */
object BudgetPlanApi {

  final case class NewBudget(
      name: Title,
      amountMinor: Long,
      currency: CurrencyCode,
      recurrence: Recurrence,
      periodLength: Option[Int],
      startDate: LocalDate,
      endDate: Option[LocalDate],
      budgetAccountIds: Option[List[BudgetAccountId]],
      categoryIds: Option[List[CategoryId]],
      excludedCategoryIds: Option[List[CategoryId]],
      income: Option[Boolean],
      rollover: Option[Boolean],
      categoryLimits: Option[List[CategoryLimit]],
      pinned: Option[Boolean]
  )

  final case class BudgetView(budget: Budget, status: Option[BudgetStatus])

  final case class PeriodSpend(period: Period, spentMinor: Long, amountMinor: Long)

  final case class PeriodTransactions(period: Period, transactions: List[Transaction])

  /**
    * Most periods [[BudgetPlanService.budgetAverages]] looks back over.
    */
  val MaxAveragePeriods = 12

  final case class NewRecurringTransaction(
      kind: RecurringTransactionKind,
      title: Title,
      budgetAccountId: BudgetAccountId,
      txKind: TransactionKind,
      amountMinor: Long,
      categoryId: Option[CategoryId],
      payeeId: Option[PayeeId],
      note: Option[FreeText],
      frequency: Frequency,
      interval: Option[Int],
      startDate: LocalDate,
      endDate: Option[LocalDate],
      maxOccurrences: Option[Int],
      autoPay: Option[Boolean],
      remindDaysBefore: Option[Int],
      /**
        * Due on the last day of the month, for monthly and yearly recurring transactions.
        */
      lastDayOfMonth: Option[Boolean] = None,
      /**
        * Payments it already had, such as those of a suggestion. They become part of it.
        */
      pastTransactionIds: Option[List[TransactionId]] = None
  )

  /**
    * A suggestion that is no recurring transaction, with the fields as they were suggested.
    */
  final case class NewRejectedRecurringTransaction(
      budgetAccountId: BudgetAccountId,
      txKind: TransactionKind,
      payeeId: Option[PayeeId],
      title: Title,
      amountMinor: Long
  )

  /**
    * The most rejected suggestions listed.
    */
  val MaxRejectedRecurringTransactions = 500

  final case class RecurringTransactionView(
      recurringTransaction: RecurringTransaction,
      nextDue: Option[LocalDate],
      monthlyCostMinor: Long
  )

  final case class UpcomingTransaction(
      recurringTransactionId: RecurringTransactionId,
      title: Title,
      kind: RecurringTransactionKind,
      txKind: TransactionKind,
      due: LocalDate,
      amountMinor: Long,
      currency: CurrencyCode,
      overdue: Boolean,
      remind: Boolean
  )

  /**
    * `loansMonthlyMinor` is the next payment of each loan, when the caller asked for the loans too.
    * It isn't part of the other amounts.
    */
  final case class SubscriptionCost(
      currency: CurrencyCode,
      monthlyMinor: Long,
      yearlyMinor: Long,
      count: Int,
      loansMonthlyMinor: Option[Long] = None
  )

  final case class NewObjective(
      kind: ObjectiveKind,
      name: Title,
      targetMinor: Long,
      currency: CurrencyCode,
      dueDate: Option[LocalDate],
      counterparty: Option[Title]
  )

}
