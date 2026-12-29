package moneystack.http.request.budget

import moneystack.model.budget.*

final case class TransferPair(expenseId: TransactionId, incomeId: TransactionId)
