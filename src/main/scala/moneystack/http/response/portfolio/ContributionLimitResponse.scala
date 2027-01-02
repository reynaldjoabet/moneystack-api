package moneystack.http.response.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{ContributionLimit, InvestmentAccountId, LimitId}
import moneystack.model.Title

/**
  * A [[ContributionLimit]] without its owner, who is always the caller.
  */
final case class ContributionLimitResponse(
    id: LimitId,
    name: Title,
    year: Int,
    limitAmount: BigDecimal,
    currency: CurrencyCode,
    accountIds: List[InvestmentAccountId],
    startDate: Option[LocalDate],
    endDate: Option[LocalDate]
)

object ContributionLimitResponse {

  def from(contributionLimit: ContributionLimit): ContributionLimitResponse =
    ContributionLimitResponse(
      id = contributionLimit.id,
      name = contributionLimit.name,
      year = contributionLimit.year,
      limitAmount = contributionLimit.limitAmount,
      currency = contributionLimit.currency,
      accountIds = contributionLimit.accountIds,
      startDate = contributionLimit.startDate,
      endDate = contributionLimit.endDate
    )

}
