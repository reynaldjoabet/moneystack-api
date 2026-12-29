package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * A savings goal funded by a share of each linked account's value.
  */
final case class Goal(
    id: GoalId,
    ownerId: Subject,
    name: Title,
    targetAmount: BigDecimal,
    currency: CurrencyCode,
    targetDate: Option[LocalDate],
    monthlyContribution: BigDecimal,
    expectedAnnualReturn: BigDecimal,
    funding: List[GoalFunding],
    createdAt: Instant
)
