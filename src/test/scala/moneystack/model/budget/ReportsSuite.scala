package moneystack.model.budget

import java.time.{Instant, YearMonth}
import java.util.UUID

import moneystack.model.{Period, Title}
import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import Fixtures.*

class ReportsSuite extends munit.FunSuite {

  private val usd      = CurrencyCode.USD
  private val eur      = CurrencyCode.EUR
  private val checking = budgetAccount(opening = 100_000)
  private val euros    = budgetAccount(eur)
  private val card     = budgetAccount(budgetAccountKind = BudgetAccountKind.CreditCard)

  private val food       = category("Food")
  private val groceries  = category("Groceries", parentCategory = Some(food))
  private val dining     = category("Dining", parentCategory = Some(food))
  private val rent       = category("Rent")
  private val salary     = category("Salary", CategoryKind.Income)
  private val categories = List(food, groceries, dining, rent, salary)

  private val fx             = FxTable(List(FxQuote(eur, usd, date(1, 1), BigDecimal("1.10"))))
  private val budgetAccounts = List(checking, euros, card).map(a => a.id -> a).toMap

  private val shop =
    transaction(checking, TransactionKind.Expense, 10_000, date(3, 3), Some(groceries))

  private val transactions = List(
    transaction(checking, TransactionKind.Income, 300_000, date(3, 1), Some(salary)),
    shop,
    transaction(checking, TransactionKind.Expense, 120_000, date(3, 5), Some(rent)),
    transaction(euros, TransactionKind.Expense, 5_000, date(3, 6), Some(dining)), // 55.00 USD
    transaction(
      checking,
      TransactionKind.Expense,
      8_000,
      date(3, 7),
      splits = List(Split(groceries.id, 6_000, None), Split(dining.id, 2_000, None))
    ),
    transaction(checking, TransactionKind.Income, 2_500, date(3, 8), refundOf = Some(shop)), // refund lowers groceries
    transaction(
      checking,
      TransactionKind.Transfer,
      50_000,
      date(3, 9),
      toBudgetAccount = Some(card)
    ),
    transaction(checking, TransactionKind.Expense, 9_000, date(2, 10), Some(groceries))
  )

  private val march   = Period(date(3, 1), date(3, 31))
  private val pairs   = InMemoryReports.entries(transactions, budgetAccounts, fx, usd).toOption.get
  private val entries = pairs.map((_, entry) => entry)

  test(
    "entries: splits, refunds as negative spending, foreign accounts converted, transfers left out"
  ) {
    assertEquals(
      entries.filter(_.kind == CategoryKind.Expense).map(_.amountMinor).sum,
      10_000L + 120_000 + 5_500 + 8_000 - 2_500 + 9_000
    )
    assertEquals(pairs.count((transactionId, _) => transactionId == transactions(4).id), 2)
    assertEquals(
      pairs
        .find((transactionId, _) => transactionId == transactions(5).id)
        .map((_, e) => (e.kind, e.categoryId, e.amountMinor)),
      Some((CategoryKind.Expense, Some(groceries.id), -2_500L))
    )
  }

  test("summary and savings rate") {
    val summary = Reports.summary(entries, march, usd, 6)
    assertEquals(summary.incomeMinor, 300_000L)
    assertEquals(summary.expenseMinor, 141_000L)
    assertEquals(summary.netMinor, 159_000L)
    assertEquals(summary.savingsRatePct, Some(BigDecimal("53.00")))
  }

  test("categories roll subcategories into their parent") {
    val byCategory = Reports.byCategory(entries, march, CategoryKind.Expense, categories)
    assertEquals(
      byCategory.map(c => (c.name, c.amountMinor)),
      List("Rent" -> 120_000L, "Food" -> 21_000L)
    )
    assertEquals(
      byCategory(1).subcategories.map(c => (c.name, c.amountMinor)),
      List("Groceries" -> 13_500L, "Dining" -> 7_500L)
    )
  }

  test("trend buckets include empty ones; comparison is against the previous period") {
    val trend = Reports.trend(entries, Period(date(2, 1), date(4, 30)), Bucket.Month)
    assertEquals(trend.map(_.expenseMinor), List(9_000L, 141_000L, 0L))
    val changes = Reports.compare(entries, Period(date(3, 1), date(3, 28)), categories)
    assert(changes.exists(c => c.name == "Food" && c.previousMinor == 9_000L))
  }

  test("cash flow links income through to spending and savings") {
    val flowLinks = Reports.cashflow(entries, march, categories)
    assert(flowLinks.contains(FlowLink("Salary", "Income", 300_000L)))
    assert(flowLinks.contains(FlowLink("Income", "Savings", 159_000L)))
    assertEquals(flowLinks.filter(_.source == "Income").map(_.valueMinor).sum, 300_000L)
  }

  test("balances apply opening balances, transfers and currency") {
    val balances = Reports
      .balances(List(checking, euros, card), transactions, date(3, 31), fx, usd)
      .toOption
      .get
      .map(b => b.budgetAccountId -> b)
      .toMap
    assertEquals(
      balances(checking.id).balanceMinor,
      100_000L + 300_000 - 10_000 - 120_000 - 8_000 + 2_500 - 50_000 - 9_000
    )
    assertEquals(balances(card.id).balanceMinor, 50_000L)
    assertEquals(balances(euros.id).baseMinor, -5_500L)
    assert(Reports.balances(List(euros), transactions, date(3, 31), FxTable.empty, usd).isLeft)
  }

  test("budget status with filters, limits and rollover") {
    val monthly = budget(Recurrence.Monthly, date(1, 1), amount = 30_000).copy(
      categoryIds = List(food.id),
      rollover = true,
      categoryLimits = List(CategoryLimit(food.id, 25_000))
    )
    val budgetStatus = Reports.status(monthly, entries, categories, date(3, 16)).get
    assertEquals(budgetStatus.period, march)
    assertEquals(budgetStatus.spentMinor, 21_000L)    // food incl. subcategories, net of the refund
    assertEquals(budgetStatus.rolloverMinor, 21_000L) // February: 30,000 - 9,000
    assertEquals(budgetStatus.availableMinor, 51_000L)
    assertEquals(budgetStatus.remainingMinor, 30_000L)
    assertEquals(budgetStatus.daysLeft, 16L)
    assertEquals(budgetStatus.dailyAllowanceMinor, 1_875L)
    assertEquals(
      budgetStatus.categories.map(c => (c.name, c.limitMinor, c.spentMinor)),
      List(("Food", Some(25_000L), 21_000L))
    )
    val excludedRent = budget(Recurrence.Monthly, date(1, 1))
      .copy(excludedCategoryIds = List(rent.id), budgetAccountIds = List(checking.id))
    assertEquals(
      Reports.status(excludedRent, entries, categories, date(3, 16)).get.spentMinor,
      10_000L + 8_000 - 2_500
    )
  }

  test("objectives: goals add contributions, loans track what is outstanding") {
    def objective(objectiveKind: ObjectiveKind) =
      Objective(
        ObjectiveId.assume(UUID.randomUUID()),
        owner,
        objectiveKind,
        Title("o"),
        100_000L,
        usd,
        None,
        None,
        false,
        Instant.EPOCH
      )
    val objectiveProgress =
      Reports.objective(
        objective(ObjectiveKind.Goal),
        List(
          TransactionKind.Expense  -> 30_000L,
          TransactionKind.Transfer -> 20_000L,
          TransactionKind.Income   -> 5_000L
        ),
        3
      )
    assertEquals(
      (objectiveProgress.amountMinor, objectiveProgress.remainingMinor, objectiveProgress.pct),
      (45_000L, 55_000L, BigDecimal("45.00"))
    )
    val lent = Reports.objective(
      objective(ObjectiveKind.Lent),
      List(TransactionKind.Expense -> 40_000L, TransactionKind.Income -> 10_000L),
      2
    )
    assertEquals(
      (lent.principalMinor, lent.repaidMinor, lent.amountMinor, lent.pct),
      (40_000L, 10_000L, 30_000L, BigDecimal("25.00"))
    )
    val borrowed = Reports.objective(
      objective(ObjectiveKind.Borrowed),
      List(TransactionKind.Income -> 40_000L, TransactionKind.Expense -> 40_000L),
      2
    )
    assertEquals((borrowed.amountMinor, borrowed.pct), (0L, BigDecimal("100.00")))
  }

  test("streaks and monthly recap") {
    val streak =
      Reports.streak(Set(date(3, 1), date(3, 2), date(3, 3), date(3, 5), date(3, 6)), date(3, 7))
    assertEquals(streak, Streak(2, 3, loggedToday = false))
    val recap =
      Reports.recap(entries, YearMonth.of(2026, 3), categories, usd, 6, Some(transactions(2).id))
    assertEquals(recap.previousExpenseMinor, 9_000L)
    assertEquals((recap.summary.transactions, recap.largestExpense), (6, Some(transactions(2).id)))
    assertEquals(recap.topCategories.head.name, "Rent")
  }

}
