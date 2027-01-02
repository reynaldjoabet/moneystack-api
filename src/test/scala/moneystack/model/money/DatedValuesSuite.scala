package moneystack.model.money

import java.time.LocalDate

import scala.collection.immutable.TreeMap

import munit.FunSuite

class DatedValuesSuite extends FunSuite {

  private def day(number: Int) = LocalDate.of(2026, 1, 1).plusDays(number.toLong)

  test("answers like a sorted map, for days before, on, between and after its own") {
    for (count <- 0 to 9) {
      val values  = (1 to count).map(n => day(n * n) -> BigDecimal(n))
      val treeMap = TreeMap.from(values)
      // In order, which needs no sorting, and the other way round
      for (datedValues <- List(DatedValues(values), DatedValues(values.reverse))) {
        for (date <- (-1 to 90).map(day)) {
          val expected = treeMap.rangeTo(date).lastOption.map((_, value) => value)
          assertEquals(datedValues.on(date), expected)
          assertEquals(
            datedValues.onOrFirst(date),
            expected.orElse(treeMap.headOption.map((_, value) => value))
          )
        }
        assertEquals(datedValues.days, treeMap.keys.toList)
      }
    }
  }

  test("the last of two values for one day counts") {
    val datedValues = DatedValues(
      List(day(1) -> BigDecimal(1), day(0) -> BigDecimal(5), day(1) -> BigDecimal(2))
    )
    assertEquals(datedValues.on(day(1)), Some(BigDecimal(2)))
    assertEquals(datedValues.on(day(0)), Some(BigDecimal(5)))
    assertEquals(datedValues.days, List(day(0), day(1)))
  }

}
