package moneystack.model.budget

import java.time.LocalDate

/**
  * What is different this time.
  *
  * @param toAmountMinor
  *   needed for transfers between currencies
  */
final case class TemplateUse(
    date: Option[LocalDate],
    amountMinor: Option[Long],
    toAmountMinor: Option[Long]
)
