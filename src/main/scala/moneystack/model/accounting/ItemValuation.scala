package moneystack.model.accounting

import moneystack.model.money.AmountMinor
import moneystack.model.Title

final case class ItemValuation(
    itemId: ItemId,
    sku: Sku,
    name: Title,
    quantity: BigDecimal,
    valueMinor: AmountMinor,
    averageCostMinor: Option[BigDecimal]
)
