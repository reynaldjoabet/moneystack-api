package moneystack.model.budget

import moneystack.model.{Frequency, Period}
import Fixtures.*

class PeriodsSuite extends munit.FunSuite {

  test("monthly budgets anchored on the 31st clamp to short months without drifting") {
    val monthly = budget(Recurrence.Monthly, date(1, 31))
    assertEquals(Periods.periodOf(monthly, date(2, 15)), Some(Period(date(1, 31), date(2, 27))))
    assertEquals(Periods.periodOf(monthly, date(2, 28)), Some(Period(date(2, 28), date(3, 30))))
    assertEquals(Periods.periodOf(monthly, date(3, 31)), Some(Period(date(3, 31), date(4, 29)))) // back on the 31st
    assertEquals(Periods.periodOf(monthly, date(1, 30)), None)
  }

  test("weekly, fortnightly, yearly and custom periods") {
    assertEquals(
      Periods.periodOf(budget(Recurrence.Weekly, date(1, 5)), date(1, 14)),
      Some(Period(date(1, 12), date(1, 18)))
    )
    assertEquals(
      Periods.periodOf(budget(Recurrence.Weekly, date(1, 5), length = 2), date(1, 20)),
      Some(Period(date(1, 19), date(2, 1)))
    )
    assertEquals(
      Periods.periodOf(budget(Recurrence.Yearly, date(4, 6)), date(1, 1, 2027)),
      Some(Period(date(4, 6), date(4, 5, 2027)))
    )
    val custom = budget(Recurrence.Custom, date(6, 1), end = Some(date(6, 20)))
    assertEquals(Periods.periodOf(custom, date(6, 10)), Some(Period(date(6, 1), date(6, 20))))
    assertEquals(Periods.periodOf(custom, date(6, 21)), None)
  }

  test("an end date truncates the last period and stops the budget") {
    val monthly = budget(Recurrence.Monthly, date(1, 1), end = Some(date(3, 15)))
    assertEquals(Periods.periodOf(monthly, date(3, 10)), Some(Period(date(3, 1), date(3, 15))))
    assertEquals(Periods.periodOf(monthly, date(4, 1)), None)
    assertEquals(
      Periods.previous(monthly, Period(date(3, 1), date(3, 15))),
      Some(Period(date(2, 1), date(2, 28)))
    )
  }

  test("recurring transaction due dates keep the anchor day and respect limits") {
    val monthlyRecurringTransaction = recurringTransaction(Frequency.Monthly, date(1, 31))
    assertEquals(
      (0 to 3).toList.flatMap(Periods.due(monthlyRecurringTransaction, _)),
      List(date(1, 31), date(2, 28), date(3, 31), date(4, 30))
    )
    val instalments = recurringTransaction(Frequency.Monthly, date(1, 1), max = Some(3))
    assertEquals(Periods.due(instalments, 3), None)
    val ending =
      recurringTransaction(Frequency.Weekly, date(1, 1), interval = 2, end = Some(date(1, 20)))
    assertEquals(
      Periods
        .occurrences(ending, date(1, 1), date(12, 31))
        .map((_, occurrenceDate) => occurrenceDate),
      List(date(1, 1), date(1, 15))
    )
    assertEquals(Periods.nextDue(instalments.copy(nextIndex = 3)), None)
    assertEquals(Periods.nextDue(monthlyRecurringTransaction.copy(active = false)), None)
  }

  test("monthly-equivalent cost") {
    assertEquals(
      Periods.monthlyCost(recurringTransaction(Frequency.Monthly, date(1, 1))),
      BigDecimal(1599)
    )
    assertEquals(
      Periods.monthlyCost(
        recurringTransaction(Frequency.Yearly, date(1, 1)).copy(amountMinor = 12000)
      ),
      BigDecimal(1000)
    )
    assertEquals(
      Periods.monthlyCost(
        recurringTransaction(Frequency.Weekly, date(1, 1)).copy(amountMinor = 1200)
      ),
      BigDecimal(5200)
    )
    assertEquals(
      Periods.monthlyCost(
        recurringTransaction(Frequency.Monthly, date(1, 1), interval = 3).copy(amountMinor = 3000)
      ),
      BigDecimal(1000)
    )
  }

}
