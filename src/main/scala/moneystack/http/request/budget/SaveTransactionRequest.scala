package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.{FreeText, Title}
import moneystack.model.budget.*

/**
  * Without `categoryId` an expense or income is categorised by its payee's default, then by rules.
  * `toAmountMinor` is needed for transfers between currencies. A new transaction without `tags`
  * starts with its category's default tags. To refund several purchases at once, split the income
  * and give each split the purchase it refunds.
  */
final case class SaveTransactionRequest(
    budgetAccountId: BudgetAccountId,
    kind: TransactionKind,
    amountMinor: Long,
    date: LocalDate,
    title: Title,
    note: Option[FreeText],
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    tags: Option[List[TagId]],
    splits: Option[List[Split]],
    toBudgetAccountId: Option[BudgetAccountId],
    toAmountMinor: Option[Long],
    refundOf: Option[TransactionId],
    objectiveId: Option[ObjectiveId],
    excludedBudgets: Option[List[BudgetId]],
    /**
      * Left out of reports and budgets. On an update, left as it was when absent.
      */
    excludeFromStats: Option[Boolean] = None
)
