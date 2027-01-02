package moneystack.model.portfolio

import moneystack.model.money.CurrencyCode

final case class RealizedGains(
    currency: CurrencyCode,
    disposals: List[Disposal],
    proceedsBase: BigDecimal,
    costBase: BigDecimal,
    realizedBase: BigDecimal
)
