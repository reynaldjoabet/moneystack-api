package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.Title

final case class CreateRejectedRecurringTransactionRequest(
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    amountMinor: Long
) {

  def newRejectedRecurringTransaction: NewRejectedRecurringTransaction =
    NewRejectedRecurringTransaction(
      budgetAccountId = budgetAccountId,
      txKind = txKind,
      payeeId = payeeId,
      title = title,
      amountMinor = amountMinor
    )

}
