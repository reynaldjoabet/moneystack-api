package moneystack.model.portfolio

import moneystack.model.money.{CurrencyCode, FxTable}

final case class ReplayContext(
    assets: Map[AssetId, Asset],
    prices: PriceTable,
    fx: FxTable,
    base: CurrencyCode
)
