package moneystack.model.portfolio

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * A position as of a date. Market values fall back to the last trade price, then to cost (`priced =
  * false`).
  */
final case class HoldingView(
    assetId: AssetId,
    symbol: Symbol,
    name: Title,
    kind: AssetKind,
    currency: CurrencyCode,
    quantity: BigDecimal,
    averageCost: BigDecimal,
    price: BigDecimal,
    priced: Boolean,
    marketValue: BigDecimal,
    marketValueBase: BigDecimal,
    costBase: BigDecimal,
    unrealizedBase: BigDecimal,
    unrealizedPct: Option[BigDecimal],
    weightPct: BigDecimal,
    accounts: List[InvestmentAccountId]
)
