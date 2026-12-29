package moneystack.model

import java.time.temporal.ChronoUnit
import java.time.LocalDate

/**
  * An inclusive date range.
  */
final case class Period(from: LocalDate, to: LocalDate) derives CanEqual {

  def contains(date: LocalDate): Boolean = !date.isBefore(from) && !date.isAfter(to)
  def days: Long                         = ChronoUnit.DAYS.between(from, to) + 1

}

object Period {

  /**
    * The shortest one with all of `dates` in it. None without any.
    */
  def around(dates: Iterable[LocalDate]): Option[Period] =
    dates.minOption.zip(dates.maxOption).map(Period(_, _))

}
