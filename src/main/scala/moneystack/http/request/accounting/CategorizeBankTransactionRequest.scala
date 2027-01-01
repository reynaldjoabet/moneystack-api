package moneystack.http.request.accounting

import moneystack.model.accounting.*

final case class CategorizeBankTransactionRequest(
    accountId: LedgerAccountId,
    contactId: Option[ContactId]
)
