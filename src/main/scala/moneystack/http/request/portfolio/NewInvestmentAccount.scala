package moneystack.http.request.portfolio

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

final case class NewInvestmentAccount(
    name: Title,
    kind: AccountKind,
    tracking: Option[Tracking],
    currency: CurrencyCode,
    group: Option[Title]
)
