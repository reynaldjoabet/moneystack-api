package moneystack.http.request.portfolio

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

final case class CreateInvestmentAccountRequest(
    name: Title,
    kind: AccountKind,
    tracking: Option[Tracking],
    currency: CurrencyCode,
    group: Option[Title]
) {

  def toNewInvestmentAccount: NewInvestmentAccount = NewInvestmentAccount(
    name = name,
    kind = kind,
    tracking = tracking,
    currency = currency,
    group = group
  )

}
