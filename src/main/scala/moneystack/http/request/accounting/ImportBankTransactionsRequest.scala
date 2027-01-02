package moneystack.http.request.accounting

final case class ImportBankTransactionsRequest(transactions: List[NewBankTransaction])
