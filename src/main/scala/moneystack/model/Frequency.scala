package moneystack.model

import java.time.temporal.ChronoUnit

/**
  * How often something comes back: a recurring transaction of the budget, or a recurring invoice or
  * bill of the books. It is every so many of `unit`.
  */
enum Frequency(val key: String, val unit: ChronoUnit) derives CanEqual {

  case Daily   extends Frequency("daily", ChronoUnit.DAYS)
  case Weekly  extends Frequency("weekly", ChronoUnit.WEEKS)
  case Monthly extends Frequency("monthly", ChronoUnit.MONTHS)
  case Yearly  extends Frequency("yearly", ChronoUnit.YEARS)

}

object Frequency extends KeyedEnum[Frequency] { def key(a: Frequency) = a.key }
