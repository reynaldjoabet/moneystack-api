package moneystack.model.portfolio

import java.time.Instant

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * @param shared
  *   whether all users have it; otherwise only the user who added it
  */
final case class Asset(
    id: AssetId,
    symbol: Symbol,
    name: Title,
    kind: AssetKind,
    currency: CurrencyCode,
    createdAt: Instant,
    shared: Boolean
)
