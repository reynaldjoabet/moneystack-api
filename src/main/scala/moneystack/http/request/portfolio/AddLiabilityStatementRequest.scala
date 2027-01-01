package moneystack.http.request.portfolio

import java.time.LocalDate

final case class AddLiabilityStatementRequest(date: LocalDate, balance: BigDecimal)
