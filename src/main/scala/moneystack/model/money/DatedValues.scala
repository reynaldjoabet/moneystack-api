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
    val found = Arrays.binarySearch(epochDays, date.toEpochDay)
    // Not there: the place where it would be, as a negative number
    val index = if (found >= 0) found else -found - 2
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
    val sorted = datedValues.toArray.sortBy(_._1.toEpochDay) // Keeps the order of equal days
    val kept   = sorted.indices
      .filter(n => n == sorted.length - 1 || !sorted(n)._1.isEqual(sorted(n + 1)._1))
      .toArray
    new DatedValues(kept.map(n => sorted(n)._1.toEpochDay), kept.map(n => sorted(n)._2))
  }

}
