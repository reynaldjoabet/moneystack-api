package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * A yearly contribution allowance shared by a group of accounts (ISA, IRA, PEA ceilings).
  */
final case class ContributionLimit(
    id: LimitId,
    ownerId: Subject,
    name: Title,
    year: Int,
    limitAmount: BigDecimal,
    currency: CurrencyCode,
    accountIds: List[InvestmentAccountId],
    startDate: Option[LocalDate],
    endDate: Option[LocalDate]
)
