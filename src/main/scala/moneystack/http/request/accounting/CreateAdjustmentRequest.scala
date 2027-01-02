package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.PriceMinor
import moneystack.model.FreeText

final case class CreateAdjustmentRequest(
    itemId: ItemId,
    date: LocalDate,
    quantity: BigDecimal,
    valueMinor: Option[PriceMinor],
    accountId: Option[LedgerAccountId],
    reason: FreeText
) {

  def newInventoryAdjustment: NewInventoryAdjustment = NewInventoryAdjustment(
    itemId = itemId,
    date = date,
    quantity = quantity,
    valueMinor = valueMinor,
    accountId = accountId,
    reason = reason
  )

}
