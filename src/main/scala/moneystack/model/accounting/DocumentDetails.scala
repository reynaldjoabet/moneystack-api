package moneystack.model.accounting

import moneystack.model.money.AmountMinor

final case class DocumentDetails(
    document: Document,
    lines: List[DocumentLine],
    paidMinor: AmountMinor,
    status: DocumentStatus
)
