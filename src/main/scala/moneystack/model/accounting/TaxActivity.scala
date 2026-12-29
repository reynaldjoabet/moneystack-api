package moneystack.model.accounting

/**
  * Taxable amount and tax per rate and document kind over a period, in base currency.
  */
final case class TaxActivity(
    kind: DocumentKind,
    taxRateId: TaxRateId,
    taxableBaseMinor: Long,
    taxBaseMinor: Long
)
