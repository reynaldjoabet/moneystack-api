package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title

/**
  * The request and response shapes of the goal and planning routes.
  */
object PlanningApi {

  final case class NewGoal(
      name: Title,
      targetAmount: BigDecimal,
      currency: CurrencyCode,
      targetDate: Option[LocalDate],
      monthlyContribution: Option[BigDecimal],
      expectedAnnualReturn: Option[BigDecimal],
      funding: List[GoalFunding]
  )

  final case class GoalProgress(goal: Goal, currentValue: BigDecimal, overview: SaveUpOverview)

}
