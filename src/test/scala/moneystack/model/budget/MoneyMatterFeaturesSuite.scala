package moneystack.model.budget

import java.util.UUID

import zio.json.*

import moneystack.model.{Frequency, Period, Title}
import moneystack.model.money.{CurrencyCode, FxTable}
import Fixtures.*

/**
  * Excluding transactions from stats, budget pace, rollover resets, period notes and tag analysis.
  */
class MoneyMatterFeaturesSuite extends munit.FunSuite {

  private val usd            = CurrencyCode.USD
  private val checking       = budgetAccount()
  private val budgetAccounts = Map(checking.id -> checking)
  private val food           = category("Food")
  private val categories     = List(food)

  private val monthly =
    budget(Recurrence.Monthly, date(1, 1), amount = 30_000).copy(categoryIds = List(food.id))

  private def entries(transactions: List[Transaction]) =
    InMemoryReports
      .entries(transactions, budgetAccounts, FxTable.empty, usd)
      .toOption
      .get
      .map((_, entry) => entry)

  test("an excluded transaction, and a refund of it, leave reports but not balances") {
    val car =
      transaction(checking, TransactionKind.Income, 900_000, date(3, 2), title = "Sold the car")
        .copy(excludeFromStats = true)
    val laptop =
      transaction(checking, TransactionKind.Expense, 150_000, date(3, 3), Some(food))
        .copy(excludeFromStats = true)
    val refund =
      transaction(checking, TransactionKind.Income, 20_000, date(3, 9), refundOf = Some(laptop))
    val lunch        = transaction(checking, TransactionKind.Expense, 1_500, date(3, 4), Some(food))
    val transactions = List(car, laptop, refund, lunch)
    val summary      = Reports.summary(entries(transactions), Period(date(3, 1), date(3, 31)), usd, 1)
    assertEquals((summary.incomeMinor, summary.expenseMinor, summary.transactions), (0L, 1_500L, 1))
    val movedBudgetAccountBalances =
      Reports.balances(List(checking), transactions, date(3, 31), FxTable.empty, usd).toOption.get
    assertEquals(
      movedBudgetAccountBalances.map(_.balanceMinor),
      List(900_000L - 150_000 + 20_000 - 1_500),
      "balances still count all of them"
    )
  }

  test("pace follows the usual share spent by this point of the period") {
    // January and February: half the month's spending by day 10.
    val history = List(1, 2).flatMap(month =>
      List(
        transaction(checking, TransactionKind.Expense, 10_000, date(month, 5), Some(food)),
        transaction(checking, TransactionKind.Expense, 10_000, date(month, 20), Some(food))
      )
    )
    val marchTransactions =
      List(transaction(checking, TransactionKind.Expense, 20_000, date(3, 4), Some(food)))
    val budgetStatus =
      Reports.status(monthly, entries(history ++ marchTransactions), categories, date(3, 10)).get
    val pace = budgetStatus.pace.get
    assertEquals(pace.source, "history")
    assertEquals(pace.expectedPct, BigDecimal("50.00"))
    assertEquals(pace.expectedMinor, 15_000L, "half of the 30,000 available")
    assertEquals((pace.ahead, pace.aheadMinor), (true, 5_000L))
  }

  test("without two earlier periods of spending, pace is the share of days elapsed") {
    val budgetStatus = Reports
      .status(
        monthly,
        entries(
          List(transaction(checking, TransactionKind.Expense, 1_000, date(3, 1), Some(food)))
        ),
        categories,
        date(3, 15)
      )
      .get
    val pace = budgetStatus.pace.get
    assertEquals(pace.source, "even")
    assertEquals(pace.expectedPct, BigDecimal("48.39"), "15 of March's 31 days")
    assertEquals(pace.ahead, false)
  }

  test("a reset period starts without the previous one's rollover, and shows its note") {
    val rolling = monthly.copy(rollover = true)
    val feb     =
      entries(List(transaction(checking, TransactionKind.Expense, 10_000, date(2, 10), Some(food))))
    assertEquals(Reports.status(rolling, feb, categories, date(3, 10)).get.rolloverMinor, 20_000L)
    val mark         = BudgetPeriodMark(rolling.id, date(3, 1), Some("Holiday month"), rolloverReset = true)
    val budgetStatus =
      Reports.status(rolling, feb, categories, date(3, 10), Map(date(3, 1) -> mark)).get
    assertEquals(
      (
        budgetStatus.rolloverMinor,
        budgetStatus.availableMinor,
        budgetStatus.rolloverReset,
        budgetStatus.note
      ),
      (0L, 30_000L, true, Some("Holiday month"))
    )
  }

  test("tag analysis counts a transaction under each of its tags, against all tagged spending and income") {
    val trip         = Tag(TagId.assume(UUID.randomUUID()), owner, Title("Trip"))
    val work         = Tag(TagId.assume(UUID.randomUUID()), owner, Title("Work"))
    val transactions = List(
      transaction(checking, TransactionKind.Income, 100_000, date(3, 1)),
      transaction(checking, TransactionKind.Expense, 6_000, date(3, 2), Some(food))
        .copy(tags = List(trip.id)),
      transaction(checking, TransactionKind.Expense, 4_000, date(3, 3), Some(food))
        .copy(tags = List(trip.id, work.id)),
      transaction(checking, TransactionKind.Expense, 9_000, date(3, 4), Some(food))
    )
    val tagTotals =
      Reports.byTag(entries(transactions), Period(date(3, 1), date(3, 31)), List(trip, work))
    assertEquals(
      tagTotals.map(t => (t.name, t.amountMinor, t.pctOfTags, t.pctOfIncome)),
      List(
        ("Trip", 10_000L, BigDecimal("71.43"), Some(BigDecimal("10.00"))),
        ("Work", 4_000L, BigDecimal("28.57"), Some(BigDecimal("4.00")))
      )
    )
  }

  test("a rule can exclude from stats, and the action survives JSON") {
    import RuleJson.given
    val rule = Rule(
      RuleId.assume(UUID.randomUUID()),
      owner,
      Title("Car sale"),
      1,
      enabled = true,
      matchAll = true,
      List(RuleCondition.Text(TextField.Title, TextOperator.ContainsAny, List("car"))),
      List(Action.ExcludeFromStats),
      0L,
      java.time.Instant.EPOCH
    )
    assert(
      Rules
        .run(
          List(rule),
          transaction(checking, TransactionKind.Income, 1, date(3, 2), title = "Sold the car")
        )
        .updatedTransaction
        .excludeFromStats
    )
    assert(
      !Rules
        .run(
          List(rule),
          transaction(checking, TransactionKind.Income, 1, date(3, 2), title = "Salary")
        )
        .updatedTransaction
        .excludeFromStats
    )
    assertEquals(
      (Action.ExcludeFromStats: Action).toJson.fromJson[Action],
      Right(Action.ExcludeFromStats)
    )
    assert(
      Rules.validate(rule.conditions, List(Action.ExcludeFromStats, Action.ExcludeFromStats)).isLeft
    )
  }

  test("without history, pace puts scheduled payments on their dates and spreads the rest evenly") {
    val rentRecurringTransaction =
      recurringTransaction(Frequency.Monthly, date(1, 1)).copy(
        budgetAccountId = checking.id,
        amountMinor = 20_000,
        categoryId = Some(food.id),
        nextIndex = 3
      )
    // March 20 is behind nextIndex without a payment, so it was skipped.
    val gym =
      recurringTransaction(Frequency.Monthly, date(1, 20)).copy(
        budgetAccountId = checking.id,
        amountMinor = 5_000,
        categoryId = Some(food.id),
        nextIndex = 3
      )
    val subscription =
      recurringTransaction(Frequency.Monthly, date(1, 25))
        .copy(budgetAccountId = checking.id, amountMinor = 1_500)
    val salaryRecurringTransaction = recurringTransaction(Frequency.Monthly, date(1, 28)).copy(
      budgetAccountId = checking.id,
      txKind = TransactionKind.Income,
      categoryId = Some(food.id)
    )
    val march          = Period(date(3, 1), date(3, 31))
    val paid           = Set(rentRecurringTransaction.id -> date(3, 1))
    val scheduledBills = Reports
      .planned(
        monthly,
        List(rentRecurringTransaction, gym, subscription, salaryRecurringTransaction),
        paid,
        march,
        categories,
        budgetAccounts,
        FxTable.empty
      )
      .toOption
      .get
    assertEquals(
      scheduledBills.map(x => (x.due, x.amountMinor, x.paid)),
      List((date(3, 1), 20_000L, true)),
      "only the rent: the gym was skipped, TV is another category, pay is income"
    )

    val spent =
      entries(List(transaction(checking, TransactionKind.Expense, 21_000, date(3, 1), Some(food))))
    val pace =
      Reports.status(monthly, spent, categories, date(3, 10), planned = scheduledBills).get.pace.get
    // (20,000 due + 10/31 of the other 10,000) / 30,000
    assertEquals(
      (pace.source, pace.expectedPct, pace.expectedMinor, pace.ahead),
      ("schedule", BigDecimal("77.42"), 23_226L, false)
    )

    val unpaid = Reports
      .planned(
        monthly,
        List(rentRecurringTransaction),
        Set.empty,
        march,
        categories,
        budgetAccounts,
        FxTable.empty
      )
      .toOption
      .get
    assertEquals(unpaid, Nil, "an occurrence behind nextIndex without a payment was skipped")
    val upcoming = Reports
      .planned(
        monthly,
        List(rentRecurringTransaction.copy(nextIndex = 2)),
        Set.empty,
        march,
        categories,
        budgetAccounts,
        FxTable.empty
      )
      .toOption
      .get
    assertEquals(
      upcoming.map(x => (x.due, x.amountMinor, x.paid)),
      List((date(3, 1), 20_000L, false)),
      "an unpaid one still ahead counts"
    )
    assertEquals(
      Reports.planned(
        monthly,
        List(rentRecurringTransaction.copy(nextIndex = 2, active = false)),
        Set.empty,
        march,
        categories,
        budgetAccounts,
        FxTable.empty
      ),
      Right(Nil),
      "a paused recurring transaction's unpaid ones don't"
    )
  }

  test("tag targets compare the share of income; tagged transfers count when asked") {
    val savings      = budgetAccount(budgetAccountKind = BudgetAccountKind.Savings)
    val both         = budgetAccounts + (savings.id -> savings)
    val save         = Tag(TagId.assume(UUID.randomUUID()), owner, Title("Savings"), Some(BigDecimal(20)))
    val funTag       = Tag(TagId.assume(UUID.randomUUID()), owner, Title("Fun"), Some(BigDecimal(10)))
    val transactions = List(
      transaction(checking, TransactionKind.Income, 100_000, date(3, 1)),
      transaction(checking, TransactionKind.Expense, 12_000, date(3, 2), Some(food))
        .copy(tags = List(funTag.id)),
      transaction(
        checking,
        TransactionKind.Transfer,
        15_000,
        date(3, 3),
        toBudgetAccount = Some(savings)
      )
        .copy(tags = List(save.id)),
      transaction(
        savings,
        TransactionKind.Transfer,
        1_000,
        date(3, 4),
        toBudgetAccount = Some(checking)
      )
        .copy(tags = List(save.id), excludeFromStats = true)
    )
    val bookedEntries =
      InMemoryReports
        .entries(transactions, both, FxTable.empty, usd)
        .toOption
        .get
        .map((_, entry) => entry)
    val movedEntries =
      InMemoryReports
        .transferEntries(transactions, both, FxTable.empty, usd)
        .toOption
        .get
        .map((_, entry) => entry)
    val march = Period(date(3, 1), date(3, 31))
    val shown =
      (tagTotals: List[TagTotal]) =>
        tagTotals.map(t => (t.name, t.amountMinor, t.targetPct, t.overTarget))
    assertEquals(
      shown(Reports.byTag(bookedEntries, march, List(save, funTag))),
      List(
        ("Fun", 12_000L, Some(BigDecimal(10)), Some(true)),
        ("Savings", 0L, Some(BigDecimal(20)), Some(false))
      )
    )
    assertEquals(
      shown(Reports.byTag(bookedEntries ++ movedEntries, march, List(save, funTag))),
      List(
        ("Savings", 15_000L, Some(BigDecimal(20)), Some(false)),
        ("Fun", 12_000L, Some(BigDecimal(10)), Some(true))
      ),
      "the transfer to savings counts once; the excluded one not at all"
    )
  }

  test("bills still due are covered, earliest first, while the budget has money left") {
    def bill(day: Int, amount: Long, paid: Boolean = false) =
      ScheduledBill(
        RecurringTransactionId.assume(UUID.randomUUID()),
        Title.assume(s"Bill $day"),
        date(3, day),
        amount,
        paid,
        covered = false
      )
    val bills = List(bill(25, 8_000), bill(1, 10_000, paid = true), bill(20, 15_000))
    // 30,000 available, 10,000 spent (the paid bill): 20,000 left pays the 20th but not also the 25th.
    val spent =
      entries(List(transaction(checking, TransactionKind.Expense, 10_000, date(3, 1), Some(food))))
    val budgetStatus = Reports.status(monthly, spent, categories, date(3, 10), planned = bills).get
    assertEquals(
      budgetStatus.bills.map(b => (b.due.getDayOfMonth, b.covered)),
      List((1, true), (20, true), (25, false))
    )
    assertEquals(budgetStatus.uncoveredMinor, 3_000L)
    val overspent =
      Reports
        .status(
          monthly,
          entries(
            List(transaction(checking, TransactionKind.Expense, 40_000, date(3, 2), Some(food)))
          ),
          categories,
          date(3, 10),
          planned = bills
        )
        .get
    assertEquals(overspent.uncoveredMinor, 23_000L, "nothing left: every unpaid bill is missing")
  }

  test("averages look at the periods before the current one, empty ones included") {
    val transactions = List(
      transaction(checking, TransactionKind.Expense, 9_000, date(1, 10), Some(food)),
      transaction(checking, TransactionKind.Expense, 12_000, date(3, 5), Some(food)),
      transaction(checking, TransactionKind.Expense, 99_000, date(4, 2), Some(food))
    )
    val averages = Reports.averages(monthly, entries(transactions), categories, date(4, 15), 12)
    assertEquals(
      (averages.periods, averages.lastSpentMinor, averages.averageSpentMinor),
      (3, Some(12_000L), Some(7_000L)),
      "Jan-Mar: 9,000, 0, 12,000"
    )
    assertEquals(
      Reports
        .averages(monthly, entries(transactions), categories, date(4, 15), 1)
        .averageSpentMinor,
      Some(12_000L)
    )
    assertEquals(
      Reports.averages(monthly, entries(transactions), categories, date(1, 15), 12).periods,
      0,
      "the first period has nothing before it"
    )
  }

  test("unbudgeted spending is what no running spending budget counts") {
    val funCategory   = category("Fun")
    val rentCategory  = category("Rent")
    val allCategories = List(food, funCategory, rentCategory)
    val foodOnly      = monthly
    val ended         = budget(Recurrence.Custom, date(1, 1), amount = 1, end = Some(date(2, 28)))
      .copy(categoryIds = List(funCategory.id))
    val incomeBudget = budget(Recurrence.Monthly, date(1, 1)).copy(income = true)
    val transactions = List(
      transaction(checking, TransactionKind.Expense, 1_000, date(3, 2), Some(food)),
      transaction(checking, TransactionKind.Expense, 2_000, date(3, 3), Some(funCategory)),
      transaction(checking, TransactionKind.Expense, 3_000, date(3, 4), Some(rentCategory)),
      transaction(checking, TransactionKind.Expense, 500, date(3, 5))
    )
    val remainingCategoryTotals = Reports.unbudgeted(
      List(foodOnly, ended, incomeBudget),
      entries(transactions),
      Period(date(3, 1), date(3, 31)),
      allCategories
    )
    assertEquals(
      remainingCategoryTotals.map(c => c.name -> c.amountMinor),
      List("Rent" -> 3_000L, "Fun" -> 2_000L, "Uncategorized" -> 500L)
    )
    assertEquals(
      Reports.unbudgeted(
        List(budget(Recurrence.Monthly, date(1, 1))),
        entries(transactions),
        Period(date(3, 1), date(3, 31)),
        allCategories
      ),
      Nil,
      "a budget with no category filter covers everything"
    )
  }

}
