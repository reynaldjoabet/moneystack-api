package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.portfolio.SaveUpInput

final case class CalculateSaveUpRequest(
    currentValue: BigDecimal,
    targetAmount: BigDecimal,
    targetDate: Option[LocalDate],
    monthlyContribution: BigDecimal,
    expectedAnnualReturn: BigDecimal
) {

  def toSaveUpInput: SaveUpInput = SaveUpInput(
    currentValue = currentValue,
    targetAmount = targetAmount,
    targetDate = targetDate,
    monthlyContribution = monthlyContribution,
    expectedAnnualReturn = expectedAnnualReturn
  )

}
