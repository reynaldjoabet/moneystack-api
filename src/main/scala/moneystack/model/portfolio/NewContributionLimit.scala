package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class NewContributionLimit(
    name: Title,
    year: Int,
    limitAmount: BigDecimal,
    currency: CurrencyCode,
    accountIds: List[InvestmentAccountId],
    startDate: Option[LocalDate],
    endDate: Option[LocalDate]
)
