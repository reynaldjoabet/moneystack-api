package moneystack.model.portfolio

import moneystack.model.money.Bps
import moneystack.model.Title

/**
  * A weighted category under a taxonomy: an ETF can be 60% `region: US`, 40% `region: Europe`.
  */
final case class Classification(
    assetId: AssetId,
    taxonomy: Taxonomy,
    category: Title,
    weightBps: Bps
)
