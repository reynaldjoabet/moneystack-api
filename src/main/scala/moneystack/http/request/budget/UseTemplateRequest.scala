package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.budget.TemplateUse

final case class UseTemplateRequest(
    date: Option[LocalDate],
    amountMinor: Option[Long],
    toAmountMinor: Option[Long]
) {

  def templateUse: TemplateUse = TemplateUse(
    date = date,
    amountMinor = amountMinor,
    toAmountMinor = toAmountMinor
  )

}
