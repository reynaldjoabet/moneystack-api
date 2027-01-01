package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.PriceMinor
import moneystack.model.FreeText

/**
  * Positive `quantity` adds stock at `valueMinor` (default: quantity x item cost price); negative
  * removes it at moving average cost. The offset goes to `accountId` (default: Inventory
  * adjustments).
  */
final case class CreateAdjustmentRequest(
    itemId: ItemId,
    date: LocalDate,
    quantity: BigDecimal,
    valueMinor: Option[PriceMinor],
    accountId: Option[LedgerAccountId],
    reason: FreeText
)
