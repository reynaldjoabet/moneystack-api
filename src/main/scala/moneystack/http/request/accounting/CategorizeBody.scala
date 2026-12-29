package moneystack.http.request.accounting

import moneystack.model.accounting.*

final case class CategorizeBody(accountId: LedgerAccountId, contactId: Option[ContactId])
