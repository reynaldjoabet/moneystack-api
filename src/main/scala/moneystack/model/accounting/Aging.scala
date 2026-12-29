package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

final case class Aging(
    kind: DocumentKind,
    asOf: LocalDate,
    currency: CurrencyCode,
    rows: List[ContactAging],
    totals: AgingBuckets,
    documents: List[AgingDocument]
)
