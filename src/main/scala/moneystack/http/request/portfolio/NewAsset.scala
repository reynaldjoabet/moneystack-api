package moneystack.http.request.portfolio

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

final case class NewAsset(symbol: Symbol, name: Title, kind: AssetKind, currency: CurrencyCode)
