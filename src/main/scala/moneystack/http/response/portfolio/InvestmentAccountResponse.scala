package moneystack.http.response.portfolio

import java.time.Instant

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{AccountKind, InvestmentAccount, InvestmentAccountId, Tracking}
import moneystack.model.Title

/**
  * A [[InvestmentAccount]] without its owner, who is always the caller.
  */
final case class InvestmentAccountResponse(
    id: InvestmentAccountId,
    name: Title,
    kind: AccountKind,
    tracking: Tracking,
    currency: CurrencyCode,
    group: Option[Title],
    active: Boolean,
    createdAt: Instant
)

object InvestmentAccountResponse {

  def from(investmentAccount: InvestmentAccount): InvestmentAccountResponse =
    InvestmentAccountResponse(
      id = investmentAccount.id,
      name = investmentAccount.name,
      kind = investmentAccount.kind,
      tracking = investmentAccount.tracking,
      currency = investmentAccount.currency,
      group = investmentAccount.group,
      active = investmentAccount.active,
      createdAt = investmentAccount.createdAt
    )

}
