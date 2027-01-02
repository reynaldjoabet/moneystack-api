package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.budget.TemplateUse

/**
  * What is different this time.
  *
  * @param toAmountMinor
  *   needed for transfers between currencies
  */
final case class UseTemplateRequest(
    date: Option[LocalDate],
    amountMinor: Option[Long],
    toAmountMinor: Option[Long]
) {

  def toTemplateUse: TemplateUse = TemplateUse(
    date = date,
    amountMinor = amountMinor,
    toAmountMinor = toAmountMinor
  )

}
