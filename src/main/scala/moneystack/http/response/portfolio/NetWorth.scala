package moneystack.http.response.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

final case class NetWorth(
    asOf: LocalDate,
    currency: CurrencyCode,
    accounts: List[NetWorthLine],
    assets: List[NetWorthLine],
    liabilities: List[NetWorthLine],
    totalAssets: BigDecimal,
    totalLiabilities: BigDecimal,
    netWorth: BigDecimal
)
