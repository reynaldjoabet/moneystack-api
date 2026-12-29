package moneystack.model.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.FreeText
import resourceserver.model.jose.Subject

final case class InventoryAdjustment(
    id: AdjustmentId,
    itemId: ItemId,
    date: LocalDate,
    quantity: BigDecimal,
    valueMinor: Long,
    accountId: LedgerAccountId,
    reason: FreeText,
    entryId: JournalEntryId,
    createdBy: Option[Subject],
    createdAt: Instant
)
