package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.budget.Fixtures.*
import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import moneystack.model.Frequency

/**
  * How often a group of repeated transactions comes back.
  */
class RecurringTransactionSuggestionsSuite extends munit.FunSuite {

  private val checking = budgetAccount()

  private def suggested(
      shortestGap: Int,
      longestGap: Int,
      last: LocalDate = date(6, 1),
      today: LocalDate = date(6, 10)
  ) =
    RecurringTransactionSuggestions
      .from(
        List(
          RepeatedTransactionGroup(
            checking.id,
            TransactionKind.Expense,
            None,
            Title("Gym"),
            None,
            3_000,
            last,
            3,
            shortestGap,
            longestGap,
            Nil
          )
        ),
        Map(checking.id -> CurrencyCode.USD),
        today
      )
      .headOption
      .map(suggestion => (suggestion.frequency, suggestion.interval, suggestion.nextDue))

  test("the gaps between the payments give the frequency, with room for weekends") {
    assertEquals(suggested(7, 7), Some((Frequency.Weekly, 1, date(6, 8))))
    assertEquals(suggested(13, 15), Some((Frequency.Weekly, 2, date(6, 15))))
    assertEquals(suggested(28, 28), Some((Frequency.Weekly, 4, date(6, 29))))
    assertEquals(suggested(28, 31), Some((Frequency.Monthly, 1, date(7, 1))))
    assertEquals(suggested(89, 92), Some((Frequency.Monthly, 3, date(9, 1))))
    assertEquals(suggested(120, 123), Some((Frequency.Monthly, 4, date(10, 1))))
    assertEquals(suggested(181, 184), Some((Frequency.Monthly, 6, date(12, 1))))
    assertEquals(suggested(365, 366), Some((Frequency.Yearly, 1, date(6, 1, 2027))))
  }

  test("no suggestion without a steady rhythm") {
    assertEquals(suggested(7, 14), None)
    assertEquals(suggested(3, 4), None)
    assertEquals(suggested(20, 34), None)
  }

  test("a payment that is late is still suggested, one that has stopped isn't") {
    assertEquals(
      suggested(30, 31, today = date(7, 20)),
      Some((Frequency.Monthly, 1, date(7, 1)))
    )
    assertEquals(suggested(30, 31, today = date(8, 1)).isDefined, true)
    assertEquals(suggested(30, 31, today = date(8, 2)), None)
  }

}
