package moneystack.model.accounting

import moneystack.model.money.AmountMinor

final case class DocumentSummary(
    document: Document,
    paidMinor: AmountMinor,
    status: DocumentStatus
)
