package moneystack.model.portfolio

import java.time.YearMonth

final case class IncomeSummary(
    total: BigDecimal,
    dividends: BigDecimal,
    interest: BigDecimal,
    byMonth: List[(YearMonth, BigDecimal)],
    byAsset: List[(AssetId, BigDecimal)],
    trailingTwelveMonths: BigDecimal
)
