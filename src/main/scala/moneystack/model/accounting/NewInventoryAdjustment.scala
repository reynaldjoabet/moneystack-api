package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.PriceMinor
import moneystack.model.FreeText

/**
  * @param quantity
  *   positive adds stock, and negative removes it at moving average cost
  * @param valueMinor
  *   what added stock is worth. None is `quantity` times the cost price of the item
  * @param accountId
  *   where the offset goes. None is Inventory adjustments
  */
final case class NewInventoryAdjustment(
    itemId: ItemId,
    date: LocalDate,
    quantity: BigDecimal,
    valueMinor: Option[PriceMinor],
    accountId: Option[LedgerAccountId],
    reason: FreeText
)
