package moneystack.http.request.portfolio

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

final case class CreateAssetRequest(
    symbol: Symbol,
    name: Title,
    kind: AssetKind,
    currency: CurrencyCode
) {

  def toNewAsset: NewAsset = NewAsset(
    symbol = symbol,
    name = name,
    kind = kind,
    currency = currency
  )

}
