package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.{AmountMinor, CurrencyCode}

final case class InventoryValuation(
    asOf: LocalDate,
    currency: CurrencyCode,
    rows: List[ItemValuation],
    totalValueMinor: AmountMinor
)
