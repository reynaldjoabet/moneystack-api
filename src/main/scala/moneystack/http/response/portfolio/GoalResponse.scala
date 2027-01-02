package moneystack.http.response.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{Goal, GoalFunding, GoalId}
import moneystack.model.Title

/**
  * A [[Goal]] without its owner, who is always the caller.
  */
final case class GoalResponse(
    id: GoalId,
    name: Title,
    targetAmount: BigDecimal,
    currency: CurrencyCode,
    targetDate: Option[LocalDate],
    monthlyContribution: BigDecimal,
    expectedAnnualReturn: BigDecimal,
    funding: List[GoalFunding],
    createdAt: Instant
)

object GoalResponse {

  def from(goal: Goal): GoalResponse = GoalResponse(
    id = goal.id,
    name = goal.name,
    targetAmount = goal.targetAmount,
    currency = goal.currency,
    targetDate = goal.targetDate,
    monthlyContribution = goal.monthlyContribution,
    expectedAnnualReturn = goal.expectedAnnualReturn,
    funding = goal.funding,
    createdAt = goal.createdAt
  )

}
