package moneystack.model.accounting

import moneystack.model.money.{AmountMinor, Bps}
import moneystack.model.Title

final case class SalesTaxLine(
    taxRateId: TaxRateId,
    code: TaxCode,
    name: Title,
    rateBps: Bps,
    salesTaxableMinor: AmountMinor,
    taxCollectedMinor: AmountMinor,
    purchasesTaxableMinor: AmountMinor,
    taxPaidMinor: AmountMinor,
    netMinor: AmountMinor
)
