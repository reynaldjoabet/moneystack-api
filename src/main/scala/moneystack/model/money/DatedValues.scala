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

  // Daily quotes can be indexed directly. Sparse histories still use the last known value.
  private val consecutive =
    epochDays.nonEmpty && epochDays.last - epochDays.head == epochDays.length - 1L

  /**
    * The latest one on or before `date`.
    */
  def on(date: LocalDate): Option[BigDecimal] = onEpochDay(date.toEpochDay)

  def onEpochDay(day: Long): Option[BigDecimal] = {
    val index =
      if (consecutive) {
        if (day < epochDays.head) -1 else (math.min(day, epochDays.last) - epochDays.head).toInt
      } else {
        val found = Arrays.binarySearch(epochDays, day)
        if (found >= 0) found else -found - 2
      }
    Option.when(index >= 0)(values(index))
  }

  /**
    * As [[on]], and for a day before the first one, the first.
    */
  def onOrFirst(date: LocalDate): Option[BigDecimal] = onOrFirstEpochDay(date.toEpochDay)

  def onOrFirstEpochDay(day: Long): Option[BigDecimal] = onEpochDay(day).orElse(values.headOption)

  /**
    * The days on which a new value starts, in order.
    */
  def days: List[LocalDate] = epochDays.toList.map(LocalDate.ofEpochDay)

}

object DatedValues {

  /**
    * In any order. Of two for the same day, the last one counts.
    */
  def apply(datedValues: Iterable[(LocalDate, BigDecimal)]): DatedValues =
    from(datedValues)(_._1, _._2)

  /**
    * Copy ordered quotes straight into the lookup arrays without making a pair for every row.
    */
  def from[A](rows: Iterable[A])(date: A => LocalDate, amount: A => BigDecimal): DatedValues = {
    val size = rows.knownSize match {
      case n if n >= 0 => n
      case _           => rows.size
    }
    val days   = new Array[Long](size)
    val values = new Array[BigDecimal](size)
    val it     = rows.iterator
    var i      = 0
    while (it.hasNext) {
      val row = it.next()
      val day = date(row).toEpochDay
      if (i > 0 && days(i - 1) >= day)
        return sortedByDay(rows.iterator.map(r => date(r) -> amount(r)).toArray)
      days(i) = day
      values(i) = amount(row)
      i += 1
    }
    new DatedValues(days, values)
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
