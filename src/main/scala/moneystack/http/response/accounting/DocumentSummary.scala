package moneystack.http.response.accounting

import moneystack.model.accounting.*
import moneystack.model.money.AmountMinor

final case class DocumentSummary(
    document: Document,
    paidMinor: AmountMinor,
    status: DocumentStatus
)
