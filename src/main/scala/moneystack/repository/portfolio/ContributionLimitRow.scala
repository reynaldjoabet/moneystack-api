package moneystack.repository.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.DbCodec

/**
  * A contribution limit as stored: its accounts are in `contribution_limit_accounts`.
  */
private[repository] final case class ContributionLimitRow(
    id: LimitId,
    ownerId: Subject,
    name: Title,
    year: Int,
    limitAmount: BigDecimal,
    currency: CurrencyCode,
    startDate: Option[LocalDate],
    endDate: Option[LocalDate]
) derives DbCodec {

  def toLimit(accountIds: List[InvestmentAccountId]): ContributionLimit =
    ContributionLimit(
      id,
      ownerId,
      name,
      year,
      limitAmount,
      currency,
      accountIds,
      startDate,
      endDate
    )

}

private[repository] object ContributionLimitRow {

  def of(contributionLimit: ContributionLimit): ContributionLimitRow =
    ContributionLimitRow(
      contributionLimit.id,
      contributionLimit.ownerId,
      contributionLimit.name,
      contributionLimit.year,
      contributionLimit.limitAmount,
      contributionLimit.currency,
      contributionLimit.startDate,
      contributionLimit.endDate
    )

}
