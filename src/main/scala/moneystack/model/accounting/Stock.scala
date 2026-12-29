package moneystack.model.accounting

import scala.math.BigDecimal.RoundingMode

/**
  * On-hand quantity and its carrying value in base currency (moving average cost).
  */
final case class Stock(itemId: ItemId, quantity: BigDecimal, valueMinor: Long) {

  /**
    * Cost of issuing `usedQuantity`; issuing everything takes the remaining value exactly.
    */
  def costOf(usedQuantity: BigDecimal): Long =
    if (usedQuantity == quantity) valueMinor
    else
      (BigDecimal(valueMinor) * usedQuantity / quantity)
        .setScale(0, RoundingMode.HALF_EVEN)
        .toLongExact

  def add(addedQuantity: BigDecimal, value: Long): Stock =
    copy(quantity = quantity + addedQuantity, valueMinor = valueMinor + value)

}
