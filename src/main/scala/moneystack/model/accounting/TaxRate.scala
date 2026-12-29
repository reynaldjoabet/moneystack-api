package moneystack.model.accounting

import java.time.Instant

import moneystack.model.money.Bps
import moneystack.model.Title

/**
  * A sales/purchase tax applied exclusive of line amounts.
  */
final case class TaxRate(
    id: TaxRateId,
    code: TaxCode,
    name: Title,
    rateBps: Bps,
    active: Boolean,
    createdAt: Instant
)
