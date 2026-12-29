package moneystack.http.response.portfolio

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*

final case class RealizedReport(
    currency: CurrencyCode,
    disposals: List[Disposal],
    proceedsBase: BigDecimal,
    costBase: BigDecimal,
    realizedBase: BigDecimal
)
