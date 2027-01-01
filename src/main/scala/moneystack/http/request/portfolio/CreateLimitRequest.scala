package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title

final case class CreateLimitRequest(
    name: Title,
    year: Int,
    limitAmount: BigDecimal,
    currency: CurrencyCode,
    accountIds: List[InvestmentAccountId],
    startDate: Option[LocalDate],
    endDate: Option[LocalDate]
)
