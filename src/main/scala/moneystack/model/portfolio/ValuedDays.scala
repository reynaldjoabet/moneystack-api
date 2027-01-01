package moneystack.model.portfolio

import java.time.LocalDate

import scala.collection.immutable.SortedSet

import moneystack.model.Period

/**
  * The days on which a report asks what positions are worth, and so the prices it needs.
  */
enum ValuedDays derives CanEqual {

  /**
    * For what only needs the books: those have the prices that were paid.
    */
  case Never

  case EachOf(period: Period)
  case On(dates: SortedSet[LocalDate])

  /**
    * The shortest period with all of them in it.
    */
  def span: Option[Period] = this match {
    case Never          => None
    case EachOf(period) => Some(period)
    case On(dates)      => Period.around(dates)
  }

}
