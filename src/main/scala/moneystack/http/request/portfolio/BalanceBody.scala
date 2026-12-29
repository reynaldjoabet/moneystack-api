package moneystack.http.request.portfolio

import java.time.LocalDate

final case class BalanceBody(date: LocalDate, balance: BigDecimal, invested: Option[BigDecimal])
