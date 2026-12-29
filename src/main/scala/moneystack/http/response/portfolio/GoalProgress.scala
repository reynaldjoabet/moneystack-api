package moneystack.http.response.portfolio

import moneystack.model.portfolio.*

final case class GoalProgress(goal: Goal, currentValue: BigDecimal, overview: SaveUpOverview)
