package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.{AmountMinor, CurrencyCode}

final case class SalesTax(
    from: LocalDate,
    to: LocalDate,
    currency: CurrencyCode,
    rows: List[SalesTaxLine],
    totalCollectedMinor: AmountMinor,
    totalPaidMinor: AmountMinor,
    netPayableMinor: AmountMinor
)
