package moneystack.model.portfolio

import java.time.LocalDate

final case class SaveUpInput(
    currentValue: BigDecimal,
    targetAmount: BigDecimal,
    targetDate: Option[LocalDate],
    monthlyContribution: BigDecimal,
    expectedAnnualReturn: BigDecimal
)
