package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class NewGoal(
    name: Title,
    targetAmount: BigDecimal,
    currency: CurrencyCode,
    targetDate: Option[LocalDate],
    monthlyContribution: Option[BigDecimal],
    expectedAnnualReturn: Option[BigDecimal],
    funding: List[GoalFunding]
)
