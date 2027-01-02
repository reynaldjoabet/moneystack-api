package moneystack.http.request.accounting

import moneystack.model.accounting.NewBankTransaction

final case class ImportBankTransactionsRequest(transactions: List[NewBankTransaction])
