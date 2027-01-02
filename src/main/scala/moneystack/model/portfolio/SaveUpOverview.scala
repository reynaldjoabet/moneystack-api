package moneystack.model.portfolio

import java.time.LocalDate

/**
  * @param health
  *   on_track, at_risk (within 90% of target), off_track, or not_applicable
  */
final case class SaveUpOverview(
    progress: BigDecimal,
    health: String,
    projectedAtTargetDate: Option[BigDecimal],
    requiredMonthlyContribution: Option[BigDecimal],
    projectedCompletion: Option[LocalDate],
    trajectory: List[SaveUpPoint]
)
