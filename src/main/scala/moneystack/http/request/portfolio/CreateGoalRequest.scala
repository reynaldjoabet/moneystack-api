package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

final case class CreateGoalRequest(
    name: Title,
    targetAmount: BigDecimal,
    currency: CurrencyCode,
    targetDate: Option[LocalDate],
    monthlyContribution: Option[BigDecimal],
    expectedAnnualReturn: Option[BigDecimal],
    funding: List[GoalFunding]
) {

  def toNewGoal: NewGoal = NewGoal(
    name = name,
    targetAmount = targetAmount,
    currency = currency,
    targetDate = targetDate,
    monthlyContribution = monthlyContribution,
    expectedAnnualReturn = expectedAnnualReturn,
    funding = funding
  )

}
