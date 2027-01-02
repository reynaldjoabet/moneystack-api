package moneystack.repository

import java.time.{Instant, LocalDate}
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.{FreeText, Title}
import moneystack.model.accounting.*
import moneystack.model.budget.*
import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.portfolio.*
import moneystack.repository.accounting.{BankingRepository, LedgerAccountRepository}
import moneystack.repository.budget.*
import moneystack.repository.portfolio.{InvestmentAccountRepository, PortfolioPlanRepository}
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import resourceserver.testkit.TestDatabase

/**
  * What is kept in two tables and read with one query: every field comes back, in order, and a row
  * without any in the other table is still there.
  */
object RowsOfTwoTablesSpec extends ZIOSpecDefault {

  given CanEqual[Goal, Goal]                           = CanEqual.derived
  given CanEqual[ContributionLimit, ContributionLimit] = CanEqual.derived
  given CanEqual[Budget, Budget]                       = CanEqual.derived
  given CanEqual[BankRule, BankRule]                   = CanEqual.derived

  private val anna = Subject.assume("anna")
  private val ben  = Subject.assume("ben")
  private val usd  = CurrencyCode.USD
  private val at   = Instant.parse("2026-01-02T03:04:05.123456Z")
  private val day  = LocalDate.of(2026, 1, 2)

  // In the order in which PostgreSQL sorts them
  private def id(number: Int) = UUID(0L, number.toLong)

  private val database = TestDatabase
    .scoped()
    .flatMap(made => PostgresDatabase.scoped(made.config))
    .flatMap(UserDatabase.make)

  private def investmentAccount(number: Int) = InvestmentAccount(
    InvestmentAccountId.assume(id(number)),
    anna,
    Title("Account"),
    AccountKind.values.head,
    Tracking.values.head,
    usd,
    None,
    true,
    at
  )

  private def goal(number: Int, funding: List[GoalFunding]) = Goal(
    GoalId.assume(id(number)),
    anna,
    Title("House"),
    BigDecimal("50000.000001"),
    usd,
    Option.when(number == 1)(day),
    BigDecimal(10),
    BigDecimal("0.05"),
    funding,
    at.plusSeconds(number.toLong)
  )

  private def contributionLimit(number: Int, accountIds: List[InvestmentAccountId]) =
    ContributionLimit(
      LimitId.assume(id(number)),
      anna,
      if (number == 1) Title("A") else Title("B"),
      2026,
      BigDecimal(7000),
      usd,
      accountIds,
      Option.when(number == 1)(day),
      Option.when(number == 1)(day.plusYears(1))
    )

  private val categories = List(1, 2).map(number =>
    Category(
      id = CategoryId.assume(id(number)),
      ownerId = anna,
      name = if (number == 1) Title("Food") else Title("Travel"),
      kind = CategoryKind.Expense,
      parentId = None,
      colour = None,
      archived = false
    )
  )

  private val budgetAccount = BudgetAccount(
    BudgetAccountId.assume(id(1)),
    anna,
    Title("Wallet"),
    BudgetAccountKind.values.head,
    usd,
    0L,
    false,
    at
  )

  private def transaction(number: Int, splits: List[Split]) = Transaction(
    id = TransactionId.assume(id(number)),
    ownerId = anna,
    budgetAccountId = budgetAccount.id,
    kind = if (number == 1) TransactionKind.Expense else TransactionKind.Income,
    amountMinor = 300,
    date = day,
    title = Title("Shop"),
    note = Some(FreeText("whole")),
    categoryId = Option.when(splits.isEmpty)(categories.head.id),
    categorySource = CategorySource.values.head,
    payeeId = None,
    tags = List(TagId.assume(id(8))),
    splits = splits,
    toBudgetAccountId = None,
    toAmountMinor = None,
    refundOf = None,
    objectiveId = None,
    recurringTransactionId = None,
    dueDate = None,
    excludedBudgets = List(BudgetId.assume(id(7))),
    importKey = Some(s"key $number"),
    createdBy = anna,
    createdAt = at.plusSeconds(number.toLong),
    excludeFromStats = true,
    needsReview = true,
    toImportKey = None
  )

  def spec = suite("what is kept in two tables")(
    test("goals with their funding, and contribution limits with their accounts") {
      val accounts = List(1, 2).map(investmentAccount)
      val goals    = List(
        goal(
          1,
          accounts.map(a =>
            GoalFunding(a.id, if (a.id == accounts.head.id) Bps(10_000) else Bps(5000))
          )
        ),
        goal(2, Nil)
      )
      val limits = List(contributionLimit(1, accounts.map(_.id)), contributionLimit(2, Nil))
      for {
        api         <- database
        repository   = PortfolioPlanRepository(api)
        _           <- ZIO.foreachDiscard(accounts)(InvestmentAccountRepository(api).create)
        created     <- ZIO.foreach(goals)(repository.createGoal)
        _           <- ZIO.foreachDiscard(limits)(repository.createLimit)
        foundGoals  <- repository.goals(anna)
        foundLimits <- repository.limits(anna)
        goalsOfBen  <- repository.goals(ben)
        limitsOfBen <- repository.limits(ben)
      } yield assertTrue(
        created == goals,
        foundGoals == goals,
        foundLimits == limits,
        goalsOfBen.isEmpty,
        limitsOfBen.isEmpty
      )
    },
    test("transactions with their splits, in order, and budgets with their category limits") {
      val List(food, travel) = categories.map(_.id): @unchecked
      val purchase           = transaction(
        1,
        List(
          Split(
            travel,
            100,
            Some(FreeText("""a "quoted" 'note' \ with €""")),
            List(TagId.assume(id(9)))
          ),
          Split(food, 200, None)
        )
      )
      val refund       = transaction(2, List(Split(food, 300, None, refundOf = Some(purchase.id))))
      val plain        = transaction(3, Nil)
      val transactions = List(purchase, refund, plain)
      val budgets      = List(1, 2).map(number =>
        Budget(
          id = BudgetId.assume(id(number)),
          ownerId = anna,
          name = if (number == 1) Title("A") else Title("B"),
          amountMinor = 500,
          currency = usd,
          recurrence = Recurrence.values.head,
          periodLength = 1,
          startDate = day,
          endDate = None,
          budgetAccountIds = List(budgetAccount.id),
          categoryIds = Nil,
          excludedCategoryIds = List(travel),
          income = false,
          rollover = true,
          categoryLimits =
            if (number == 1)
              List(CategoryLimit(food, 9_007_199_254_740_993L), CategoryLimit(travel, 2))
            else Nil,
          pinned = false,
          archived = false,
          createdAt = at
        )
      )
      for {
        api            <- database
        catalog         = CatalogRepository(api)
        repository      = TransactionRepository(api)
        plans           = BudgetPlanRepository(api)
        _              <- BudgetAccountRepository(api).create(budgetAccount)
        _              <- ZIO.foreachDiscard(categories)(catalog.createCategory)
        inserted       <- ZIO.foreach(transactions)(repository.insert)
        createdBudgets <- ZIO.foreach(budgets)(plans.createBudget)
        all            <- repository.forBudgetAccounts(anna, List(budgetAccount.id))
        between        <- repository.between(anna, List(budgetAccount.id), day, day)
        found          <- ZIO.foreach(transactions)(t => repository.find(anna, t.id))
        byIds          <- repository.byIds(anna, transactions.map(_.id))
        awaiting       <- repository.awaitingReview(anna, List(budgetAccount.id), 2)
        foundBudgets   <- plans.budgets(anna)
        ofBen          <- repository.forBudgetAccounts(ben, List(budgetAccount.id))
        // The other way round, to see that the splits are replaced and keep their new order
        changed       = purchase.copy(splits = purchase.splits.reverse)
        _            <- repository.replace(anna, changed)
        foundChanged <- repository.find(anna, purchase.id)
      } yield assertTrue(
        inserted == transactions,
        all == transactions,
        between == transactions,
        found.flatten == transactions,
        byIds.sortBy(_.createdAt) == transactions,
        awaiting == List(plain, refund),
        createdBudgets == budgets,
        foundBudgets == budgets,
        ofBen.isEmpty,
        foundChanged.contains(changed)
      )
    },
    test("bank rules with every field and operator of a condition, in order") {
      val conditions = BankRuleOperator.values.toList.zipWithIndex.map((operator, index) =>
        BankRuleCondition(
          if (index % 2 == 0) BankRuleField.Description else BankRuleField.Amount,
          operator,
          s"value $index"
        )
      )
      def bankRule(number: Int, conditions: List[BankRuleCondition]) = BankRule(
        BankRuleId.assume(id(number)),
        Title("Rule"),
        number,
        BankRuleApplyTo.values.head,
        Conjunction.values.head,
        conditions,
        SystemAccounts.GeneralExpenses.id,
        None,
        true,
        true,
        at
      )
      val expenses = LedgerAccount(
        SystemAccounts.GeneralExpenses.id,
        SystemAccounts.GeneralExpenses.code,
        SystemAccounts.GeneralExpenses.name,
        SystemAccounts.GeneralExpenses.accountType,
        usd,
        None,
        true,
        at
      )
      val bankRules = List(bankRule(1, conditions.reverse), bankRule(2, Nil))
      for {
        api     <- database
        _       <- api.connectWithoutUser(LedgerAccountRepository.ensure(expenses))
        created <- api.transactWithoutUser(bankRules.map(BankingRepository.createRule(_)))
        found   <- api.connectWithoutUser(BankingRepository.rules)
      } yield assertTrue(created == bankRules, found == bankRules)
    }
  )

}
