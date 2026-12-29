package moneystack.model.portfolio

import java.time.LocalDate

/**
  * The closing price of a day, of an asset that is already known.
  */
final case class ClosePrice(date: LocalDate, close: BigDecimal) derives CanEqual
