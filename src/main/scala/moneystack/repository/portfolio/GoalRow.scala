package moneystack.repository.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.DbCodec

/**
  * A goal as stored: its funding is in `goal_funding`.
  */
private[repository] final case class GoalRow(
    id: GoalId,
    ownerId: Subject,
    name: Title,
    targetAmount: BigDecimal,
    currency: CurrencyCode,
    targetDate: Option[LocalDate],
    monthlyContribution: BigDecimal,
    expectedAnnualReturn: BigDecimal,
    createdAt: Instant
) derives DbCodec {

  def toGoal(funding: List[GoalFunding]): Goal =
    Goal(
      id,
      ownerId,
      name,
      targetAmount,
      currency,
      targetDate,
      monthlyContribution,
      expectedAnnualReturn,
      funding,
      createdAt
    )

}

private[repository] object GoalRow {

  def of(goal: Goal): GoalRow =
    GoalRow(
      goal.id,
      goal.ownerId,
      goal.name,
      goal.targetAmount,
      goal.currency,
      goal.targetDate,
      goal.monthlyContribution,
      goal.expectedAnnualReturn,
      goal.createdAt
    )

}
