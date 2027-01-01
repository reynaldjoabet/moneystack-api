package moneystack.http.request.budget

import java.time.LocalDate

/**
  * What is different this time. `toAmountMinor` is needed for transfers between currencies.
  */
final case class UseTemplateRequest(
    date: Option[LocalDate],
    amountMinor: Option[Long],
    toAmountMinor: Option[Long]
)
