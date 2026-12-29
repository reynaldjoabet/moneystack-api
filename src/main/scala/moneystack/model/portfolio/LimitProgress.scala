package moneystack.model.portfolio

import java.time.LocalDate

final case class LimitProgress(
    limit: ContributionLimit,
    from: LocalDate,
    to: LocalDate,
    contributed: BigDecimal,
    remaining: BigDecimal,
    usedPct: BigDecimal
)
