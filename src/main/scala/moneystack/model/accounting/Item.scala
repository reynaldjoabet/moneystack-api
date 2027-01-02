package moneystack.model.accounting

import java.time.Instant

import moneystack.model.money.PriceMinor
import moneystack.model.Title

/**
  * @param expenseAccountId
  *   cost of goods sold for inventory items, the purchase expense otherwise
  * @param inventoryAccountId
  *   set for inventory items only
  */
final case class Item(
    id: ItemId,
    sku: Sku,
    name: Title,
    kind: ItemKind,
    sellPriceMinor: Option[PriceMinor],
    costPriceMinor: Option[PriceMinor],
    incomeAccountId: LedgerAccountId,
    expenseAccountId: LedgerAccountId,
    inventoryAccountId: Option[LedgerAccountId],
    active: Boolean,
    createdAt: Instant
)
