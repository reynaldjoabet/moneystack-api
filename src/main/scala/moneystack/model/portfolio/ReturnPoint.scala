package moneystack.model.portfolio

import java.time.LocalDate

final case class ReturnPoint(date: LocalDate, value: BigDecimal, cumulativeTwr: BigDecimal)
