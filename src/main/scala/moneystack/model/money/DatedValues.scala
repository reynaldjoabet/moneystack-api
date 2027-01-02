package moneystack.model.money

import java.time.LocalDate
import java.util.Arrays

/**
  * Values that each count from their day until the next one, such as prices and exchange rates.
  *
  * Two arrays, and not a `TreeMap`: a report asks for the value of a day many thousand times, and
  * `rangeTo` of a tree builds a new tree for each answer, which was half of the time of a long
  * report.
  */
final class DatedValues private (epochDays: Array[Long], values: Array[BigDecimal]) {

  /**
    * The latest one on or before `date`.
    */
  def on(date: LocalDate): Option[BigDecimal] = {
    val searchResult = Arrays.binarySearch(epochDays, date.toEpochDay)
    // Not there: the place where it would be, as a negative number
    val index = if (searchResult >= 0) searchResult else -searchResult - 2
    Option.when(index >= 0)(values(index))
  }

  /**
    * As [[on]], and for a day before the first one, the first.
    */
  def onOrFirst(date: LocalDate): Option[BigDecimal] = on(date).orElse(values.headOption)

  /**
    * The days on which a new value starts, in order.
    */
  def days: List[LocalDate] = epochDays.toList.map(LocalDate.ofEpochDay)

}

object DatedValues {

  /**
    * In any order. Of two for the same day, the last one counts.
    */
  def apply(datedValues: Iterable[(LocalDate, BigDecimal)]): DatedValues = {
    val inGivenOrder = datedValues.toArray
    val epochDays    = inGivenOrder.map((date, _) => date.toEpochDay)
    // What the database answers nearly always is, and sorting was a large part of a long report
    if ((1 until epochDays.length).forall(n => epochDays(n - 1) < epochDays(n)))
      new DatedValues(epochDays, inGivenOrder.map((_, amount) => amount))
    else sortedByDay(inGivenOrder)
  }

  private def sortedByDay(datedValues: Array[(LocalDate, BigDecimal)]): DatedValues = {
    val sorted                        = datedValues.sortBy((date, _) => date.toEpochDay) // Keeps the order of equal days
    def dateAt(index: Int): LocalDate = {
      val (date, _) = sorted(index)
      date
    }
    val lastIndicesByDate = sorted.indices
      .filter(n => n == sorted.length - 1 || !dateAt(n).isEqual(dateAt(n + 1)))
      .toArray
    new DatedValues(
      lastIndicesByDate.map(n => dateAt(n).toEpochDay),
      lastIndicesByDate.map { index =>
        val (_, amount) = sorted(index)
        amount
      }
    )
  }

}
