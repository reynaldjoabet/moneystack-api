package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.{FreeText, Title}
import moneystack.model.budget.*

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
    excludeFromStats: Option[Boolean] = None
) {

  def transactionInput: TransactionInput = TransactionInput(
    budgetAccountId = budgetAccountId,
    kind = kind,
    amountMinor = amountMinor,
    date = date,
    title = title,
    note = note,
    categoryId = categoryId,
    payeeId = payeeId,
    tags = tags,
    splits = splits,
    toBudgetAccountId = toBudgetAccountId,
    toAmountMinor = toAmountMinor,
    refundOf = refundOf,
    objectiveId = objectiveId,
    excludedBudgets = excludedBudgets,
    excludeFromStats = excludeFromStats
  )

}
