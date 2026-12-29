package moneystack.http.response.portfolio

import java.time.LocalDate

final case class NetWorthPoint(
    date: LocalDate,
    investments: BigDecimal,
    otherAssets: BigDecimal,
    liabilities: BigDecimal,
    netWorth: BigDecimal
)
