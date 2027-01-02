package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.Title

/**
  * A suggestion that is no recurring transaction, with the fields as they were suggested.
  */
final case class CreateRejectedRecurringTransactionRequest(
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    amountMinor: Long
) {

  def toNewRejectedRecurringTransaction: NewRejectedRecurringTransaction =
    NewRejectedRecurringTransaction(
      budgetAccountId = budgetAccountId,
      txKind = txKind,
      payeeId = payeeId,
      title = title,
      amountMinor = amountMinor
    )

}
