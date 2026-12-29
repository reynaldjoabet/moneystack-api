package moneystack.http.request.portfolio

import java.time.LocalDate

final case class StatementBody(date: LocalDate, balance: BigDecimal)
