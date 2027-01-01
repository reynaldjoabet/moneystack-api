package moneystack.http.request.portfolio

import java.time.LocalDate

final case class RecordAccountBalanceRequest(
    date: LocalDate,
    balance: BigDecimal,
    invested: Option[BigDecimal]
)
