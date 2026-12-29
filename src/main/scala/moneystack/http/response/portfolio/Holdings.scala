package moneystack.http.response.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*

final case class Holdings(
    asOf: LocalDate,
    currency: CurrencyCode,
    positions: List[HoldingView],
    cash: BigDecimal,
    investments: BigDecimal,
    total: BigDecimal,
    costBasis: BigDecimal,
    unrealized: BigDecimal
)
