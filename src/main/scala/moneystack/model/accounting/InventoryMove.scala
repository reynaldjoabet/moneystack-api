package moneystack.model.accounting

import java.time.LocalDate
import java.util.UUID

/**
  * A signed change to stock. History is append-only; `item_stock` holds the running position.
  */
final case class InventoryMove(
    itemId: ItemId,
    date: LocalDate,
    quantity: BigDecimal,
    valueMinor: Long,
    source: JournalSource,
    sourceId: UUID
)
