package moneystack.service.budget

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.budget.{
  CreateBudgetAccountRequest,
  CreateBudgetRequest,
  CreateCategoryRequest,
  CreatePayeeRequest,
  CreateRecurringTransactionRequest,
  CreateRejectedRecurringTransactionRequest,
  CreateRuleRequest,
  Filter,
  SaveTransactionRequest
}
import moneystack.model.{Frequency, Title}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.repository.budget.MergeRepository
import moneystack.testkit.{BudgetServices, TestServices}
import resourceserver.model.jose.Subject

/**
  * Merging, over Postgres: everything that referred to the one that goes refers to the other one
  * afterwards, no money appears or disappears, and nobody merges what isn't theirs.
  */
object MergeSpec extends ZIOSpecDefault {

  given CanEqual[MergeReport, MergeReport]                     = CanEqual.derived
  given CanEqual[CategoryLimit, CategoryLimit]                 = CanEqual.derived
  given CanEqual[Category, Category]                           = CanEqual.derived
  given CanEqual[BudgetAccountBalances, BudgetAccountBalances] = CanEqual.derived

  private val usd            = CurrencyCode.USD
  private def date(day: Int) = LocalDate.of(2026, 1, day)
  private def newUser        = Subject.assume(UUID.randomUUID().toString)
  private val everything     = Filter(None, None, None, date(1), LocalDate.of(2026, 12, 31), 100)

  private val module = ZIO.service[BudgetServices]

  private def account(
      owner: Subject,
      name: Title,
      opening: Long = 0L,
      currency: CurrencyCode = usd
  ) = module.flatMap(
    _.money.createBudgetAccount(
      owner,
      CreateBudgetAccountRequest(name, BudgetAccountKind.Checking, currency, Some(opening))
    )
  )

  private def newTransaction(
      budgetAccount: BudgetAccount,
      amountMinor: Long,
      kind: TransactionKind = TransactionKind.Expense
  ) = SaveTransactionRequest(
    budgetAccount.id,
    kind,
    amountMinor,
    date(5),
    Title("Something"),
    None,
    None,
    None,
    None,
    None,
    None,
    None,
    None,
    None,
    None
  )

  private def transfer(from: BudgetAccount, to: BudgetAccount, sent: Long, received: Long) =
    newTransaction(from, sent, TransactionKind.Transfer)
      .copy(toBudgetAccountId = Some(to.id), toAmountMinor = Some(received))

  private def category(owner: Subject, name: Title, parent: Option[Category] = None) =
    module.flatMap(
      _.money.createCategory(
        owner,
        CreateCategoryRequest(name, CategoryKind.Expense, parent.map(_.id), None)
      )
    )

  private def budget(name: Title) = CreateBudgetRequest(
    name = name,
    amountMinor = 10_000,
    currency = usd,
    recurrence = Recurrence.Monthly,
    periodLength = None,
    startDate = date(1),
    endDate = None,
    budgetAccountIds = None,
    categoryIds = None,
    excludedCategoryIds = None,
    income = None,
    rollover = None,
    categoryLimits = None,
    pinned = None
  )

  private def recurring(budgetAccount: BudgetAccount) = CreateRecurringTransactionRequest(
    kind = RecurringTransactionKind.Bill,
    title = Title("Rent"),
    budgetAccountId = budgetAccount.id,
    txKind = TransactionKind.Expense,
    amountMinor = 500,
    categoryId = None,
    payeeId = None,
    note = None,
    frequency = Frequency.Monthly,
    interval = None,
    startDate = LocalDate.of(2026, 6, 1),
    endDate = None,
    maxOccurrences = None,
    autoPay = None,
    remindDaysBefore = None
  )

  private def rule(conditions: List[RuleCondition], actions: List[Action]) =
    CreateRuleRequest(Title("Rule"), None, None, conditions, actions)

  private val anyTitle =
    RuleCondition.Text(TextField.Title, TextOperator.ContainsAny, List("nothing has this"))

  private def balances(owner: Subject) =
    module.flatMap(_.insights.balances(owner, LocalDate.of(2026, 12, 31), usd))

  def spec = suite("merging, over Postgres")(
    test("a category: transactions, splits, plans, limits, rules and the trash follow") {
      val testUser = newUser
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        food     <- category(testUser, Title("Eating"))
        goes     <- category(testUser, Title("Eating out"))
        other    <- category(testUser, Title("Something else"))
        child    <- category(testUser, Title("Lunch"), Some(goes))
        payee    <- services.money.createPayee(
                   testUser,
                   CreatePayeeRequest(Title("Cafe"), None, Some(goes.id))
                 )
        plain <- services.money.addTransaction(
                   testUser,
                   newTransaction(main, 100).copy(categoryId = Some(goes.id))
                 )
        split <- services.money.addTransaction(
                   testUser,
                   newTransaction(main, 300).copy(splits =
                     Some(List(Split(goes.id, 100, None), Split(other.id, 200, None)))
                   )
                 )
        untouched <- services.money.addTransaction(
                       testUser,
                       newTransaction(main, 50).copy(categoryId = Some(other.id))
                     )
        deleted <- services.money.addTransaction(
                     testUser,
                     newTransaction(main, 70).copy(categoryId = Some(goes.id))
                   )
        _ <- services.money.deleteTransaction(testUser, deleted.id)
        _ <- services.plans.createRecurringTransaction(
               testUser,
               recurring(main).copy(categoryId = Some(goes.id))
             )
        limits <- services.plans.createBudget(
                    testUser,
                    budget(Title("Both")).copy(
                      categoryIds = Some(List(food.id, goes.id)),
                      categoryLimits =
                        Some(List(CategoryLimit(food.id, 100), CategoryLimit(goes.id, 200)))
                    )
                  )
        half <- services.plans.createBudget(
                  testUser,
                  budget(Title("Half")).copy(
                    categoryIds = Some(List(goes.id)),
                    excludedCategoryIds = Some(List(food.id, other.id))
                  )
                )
        without <- services.plans.createBudget(
                     testUser,
                     budget(Title("Without")).copy(excludedCategoryIds = Some(List(goes.id)))
                   )
        _ <- services.money.createRule(
               testUser,
               rule(List(anyTitle), List(Action.SetCategory(goes.id)))
             )
        report       <- services.merges.mergeCategories(testUser, goes.id, food.id)
        transactions <- services.money.transactions(testUser, everything)
        categories   <- services.money.categories(testUser)
        payees       <- services.money.payees(testUser)
        rules        <- services.money.rules(testUser)
        trashed      <- services.money.trash(testUser)
        planned      <- services.plans.recurringTransactions(testUser)
        budgetViews  <- services.plans.budgets(testUser, date(10))
        found         = transactions.map(t => t.id -> t).toMap
        budgets       = budgetViews.map(view => view.budget.id -> view.budget).toMap
      } yield assertTrue(
        report == MergeReport(2, 0),
        found(plain.id).categoryId.contains(food.id),
        found(split.id).splits.map(_.categoryId) == List(food.id, other.id),
        found(untouched.id).categoryId.contains(other.id),
        !categories.exists(_.id == goes.id),
        categories.find(_.id == child.id).flatMap(_.parentId).contains(food.id),
        payees.find(_.id == payee.id).flatMap(_.defaultCategoryId).contains(food.id),
        rules.flatMap(_.actions) == List(Action.SetCategory(food.id)),
        trashed.map(_.transaction.categoryId) == List(Some(food.id)),
        planned.map(_.recurringTransaction.categoryId) == List(Some(food.id)),
        budgets(limits.id).categoryIds == List(food.id),
        budgets(limits.id).categoryLimits == List(CategoryLimit(food.id, 300)),
        budgets(half.id).categoryIds == List(food.id),
        budgets(half.id).excludedCategoryIds == List(other.id),
        budgets(without.id).excludedCategoryIds == List(food.id)
      )
    },
    test("categories that can't become one are refused, and stay as they were") {
      val testUser = newUser
      for {
        services  <- module
        _         <- account(testUser, Title("Main"))
        parent    <- category(testUser, Title("Parent"))
        child     <- category(testUser, Title("Child"), Some(parent))
        top       <- category(testUser, Title("Top"))
        below     <- category(testUser, Title("Below"), Some(top))
        archived  <- category(testUser, Title("Old"))
        _         <- services.money.setCategoryArchived(testUser, archived.id, true)
        income    <- services.money.categories(testUser).map(_.find(_.kind == CategoryKind.Income).get)
        before    <- services.money.categories(testUser)
        itself    <- services.merges.mergeCategories(testUser, top.id, top.id).flip
        ownChild  <- services.merges.mergeCategories(testUser, parent.id, child.id).flip
        tooDeep   <- services.merges.mergeCategories(testUser, parent.id, below.id).flip
        otherKind <- services.merges.mergeCategories(testUser, top.id, income.id).flip
        toOld     <- services.merges.mergeCategories(testUser, top.id, archived.id).flip
        after     <- services.money.categories(testUser)
      } yield assertTrue(
        itself == BudgetError.Invalid("it can't be merged into itself"),
        ownChild ==
          BudgetError.Invalid("a category can't be merged into one of its own subcategories"),
        tooDeep ==
          BudgetError.Invalid(
            "a category with subcategories can only be merged into a top-level one"
          ),
        otherKind == BudgetError.Invalid("an income and an expense category can't be merged"),
        toOld == BudgetError.Invalid("category Old is archived"),
        after == before
      )
    },
    test("a payee: the other one is recognised by its name and aliases") {
      val testUser = newUser
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        food     <- category(testUser, Title("Eating"))
        into     <-
          services.money
            .createPayee(testUser, CreatePayeeRequest(Title("Cafe"), Some(List("CAFE 1")), None))
        goes <- services.money.createPayee(
                  testUser,
                  CreatePayeeRequest(
                    Title("Coffee Shop"),
                    Some(List("CAFE 1", "COFFEE LTD")),
                    Some(food.id)
                  )
                )
        paid <-
          services.money
            .addTransaction(testUser, newTransaction(main, 100).copy(payeeId = Some(goes.id)))
        _ <- services.plans.createRecurringTransaction(
               testUser,
               recurring(main).copy(payeeId = Some(goes.id))
             )
        rejected = (payeeId: PayeeId, amountMinor: Long) =>
                     services.plans.rejectRecurringTransaction(
                       testUser,
                       CreateRejectedRecurringTransactionRequest(
                         main.id,
                         TransactionKind.Expense,
                         Some(payeeId),
                         Title("Coffee"),
                         amountMinor
                       )
                     )
        // The first two say the same once the payees are one
        _ <- rejected(goes.id, 100) *> rejected(into.id, 100) *> rejected(goes.id, 900)
        _ <- services.money.createRule(
               testUser,
               rule(
                 List(RuleCondition.Payee(true, List(into.id, goes.id))),
                 List(Action.SetPayee(goes.id))
               )
             )
        report       <- services.merges.mergePayees(testUser, goes.id, into.id)
        payees       <- services.money.payees(testUser)
        transactions <- services.money.transactions(testUser, everything)
        rules        <- services.money.rules(testUser)
        planned      <- services.plans.recurringTransactions(testUser)
        rejections   <- services.plans.rejectedRecurringTransactions(testUser)
        next         <-
          services.money
            .addTransaction(testUser, newTransaction(main, 200).copy(title = Title("COFFEE LTD")))
      } yield assertTrue(
        report == MergeReport(1, 0),
        payees.map(_.id) == List(into.id),
        payees.flatMap(_.aliases) == List("CAFE 1", "Coffee Shop", "COFFEE LTD"),
        payees.flatMap(_.defaultCategoryId) == List(food.id),
        transactions.find(_.id == paid.id).flatMap(_.payeeId).contains(into.id),
        rules.flatMap(_.conditions) == List(RuleCondition.Payee(true, List(into.id))),
        rules.flatMap(_.actions) == List(Action.SetPayee(into.id)),
        planned.map(_.recurringTransaction.payeeId) == List(Some(into.id)),
        rejections.map(_.amountMinor).sorted == List(100L, 900L),
        rejections.forall(_.payeeId.contains(into.id)),
        next.payeeId.contains(into.id)
      )
    },
    test("a tag: nothing has the same one twice") {
      val testUser = newUser
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        food     <- category(testUser, Title("Eating"))
        into     <- services.money.createTag(testUser, Title("trip"))
        goes     <- services.money.createTag(testUser, Title("travel"))
        other    <- services.money.createTag(testUser, Title("other"))
        both     <- services.money.addTransaction(
                  testUser,
                  newTransaction(main, 100).copy(tags = Some(List(goes.id, other.id, into.id)))
                )
        one <- services.money.addTransaction(
                 testUser,
                 newTransaction(main, 100).copy(tags = Some(List(other.id, goes.id)))
               )
        split <- services.money.addTransaction(
                   testUser,
                   newTransaction(main, 100).copy(splits =
                     Some(List(Split(food.id, 100, None, List(goes.id, into.id))))
                   )
                 )
        deleted <- services.money.addTransaction(
                     testUser,
                     newTransaction(main, 100).copy(tags = Some(List(goes.id, into.id)))
                   )
        _ <- services.money.deleteTransaction(testUser, deleted.id)
        _ <- services.money.setDefaultTags(testUser, food.id, List(goes.id, into.id), false)
        _ <-
          services.money
            .createRule(testUser, rule(List(anyTitle), List(Action.AddTags(List(goes.id)))))
        report       <- services.merges.mergeTags(testUser, goes.id, into.id)
        restored     <- services.money.restoreTransaction(testUser, deleted.id)
        transactions <- services.money.transactions(testUser, everything)
        tags         <- services.money.tags(testUser)
        categories   <- services.money.categories(testUser)
        rules        <- services.money.rules(testUser)
        found         = transactions.map(t => t.id -> t).toMap
      } yield assertTrue(
        report == MergeReport(3, 0),
        found(both.id).tags == List(other.id, into.id),
        found(one.id).tags == List(other.id, into.id),
        found(split.id).splits.flatMap(_.tags) == List(into.id),
        restored.tags == List(into.id),
        tags.map(_.id).toSet == Set(into.id, other.id),
        categories.find(_.id == food.id).map(_.defaultTags).contains(List(into.id)),
        rules.flatMap(_.actions) == List(Action.AddTags(List(into.id)))
      )
    },
    test("an account: the balance is that of both, and an import isn't recorded twice") {
      val testUser = newUser
      val rows     = "date,title,amount\n2026-01-03,Shop,-5\n"
      for {
        services <- module
        into     <- account(testUser, Title("Main"), 1_000)
        goes     <- account(testUser, Title("Main again"), 50)
        savings  <- account(testUser, Title("Savings"))
        _        <- services.money.importStatement(testUser, into.id, rows, false)
        _        <-
          services.money.importStatement(testUser, goes.id, rows + "2026-01-04,Cinema,-7\n", false)
        _       <- services.money.addTransaction(testUser, transfer(goes, savings, 20, 20))
        _       <- services.money.addTransaction(testUser, transfer(savings, goes, 3, 3))
        deleted <- services.money.addTransaction(testUser, newTransaction(goes, 400))
        _       <- services.money.deleteTransaction(testUser, deleted.id)
        _       <- services.plans.createRecurringTransaction(testUser, recurring(goes))
        planned <- services.plans.createBudget(
                     testUser,
                     budget(Title("B")).copy(budgetAccountIds = Some(List(into.id, goes.id)))
                   )
        _ <- services.money.createRule(
               testUser,
               rule(
                 List(RuleCondition.BudgetAccount(true, List(goes.id))),
                 List(Action.ExcludeFromStats)
               )
             )
        before       <- balances(testUser)
        report       <- services.merges.mergeBudgetAccounts(testUser, goes.id, into.id, false)
        after        <- balances(testUser)
        accounts     <- services.money.budgetAccounts(testUser)
        transactions <- services.money.transactions(testUser, everything)
        rules        <- services.money.rules(testUser)
        recurring    <- services.plans.recurringTransactions(testUser)
        budgets      <- services.plans.budgets(testUser, date(10))
        imports      <- services.money.imports(testUser)
        again        <-
          services.money.importStatement(testUser, into.id, rows + "2026-01-04,Cinema,-7\n", false)
        restored <- services.money.restoreTransaction(testUser, deleted.id)
      } yield assertTrue(
        // Two rows of its own import, and a transfer each way
        report == MergeReport(4, 0),
        before.netWorthMinor == after.netWorthMinor,
        accounts.map(_.budgetAccount.id).toSet == Set(into.id, savings.id),
        transactions.size == 5,
        !transactions.exists(t =>
          t.budgetAccountId == goes.id || t.toBudgetAccountId.contains(goes.id)
        ),
        rules.flatMap(_.conditions) == List(RuleCondition.BudgetAccount(true, List(into.id))),
        recurring.map(_.recurringTransaction.budgetAccountId) == List(into.id),
        budgets
          .find(_.budget.id == planned.id)
          .map(_.budget.budgetAccountIds)
          .contains(List(into.id)),
        imports.map(_.budgetAccountId) == List(into.id, into.id),
        again.imported == 0,
        restored.budgetAccountId == into.id
      )
    },
    test("transfers between two accounts are only deleted when the request says so") {
      val testUser = newUser
      for {
        services <- module
        into     <- account(testUser, Title("Main"), 1_000)
        goes     <- account(testUser, Title("Main again"))
        // One of them had a fee of 5, which is still gone afterwards
        _            <- services.money.addTransaction(testUser, transfer(into, goes, 105, 100))
        _            <- services.money.addTransaction(testUser, transfer(goes, into, 30, 30))
        trashed      <- services.money.addTransaction(testUser, transfer(into, goes, 1, 1))
        _            <- services.money.deleteTransaction(testUser, trashed.id)
        before       <- balances(testUser)
        refused      <- services.merges.mergeBudgetAccounts(testUser, goes.id, into.id, false).flip
        kept         <- services.money.transactions(testUser, everything)
        unchanged    <- balances(testUser)
        report       <- services.merges.mergeBudgetAccounts(testUser, goes.id, into.id, true)
        after        <- balances(testUser)
        transactions <- services.money.transactions(testUser, everything)
        trash        <- services.money.trash(testUser)
      } yield assertTrue(
        refused == BudgetError.TransfersBetween(2),
        kept.size == 2,
        unchanged == before,
        report == MergeReport(0, 2),
        before.netWorthMinor == 995L,
        after.netWorthMinor == 995L,
        transactions.isEmpty,
        // It couldn't be restored any more
        trash.isEmpty
      )
    },
    test("an import recognises what came through several merges, and there is a limit to them") {
      val testUser = newUser
      val rows     = "date,title,amount\n2026-01-03,Shop,-5\n"
      for {
        services <- module
        first    <- account(testUser, Title("First"))
        second   <- account(testUser, Title("Second"))
        last     <- account(testUser, Title("Last"))
        _        <- services.money.importStatement(testUser, first.id, rows, false)
        _        <- services.merges.mergeBudgetAccounts(testUser, first.id, second.id, false)
        _        <- services.merges.mergeBudgetAccounts(testUser, second.id, last.id, false)
        again    <- services.money.importStatement(testUser, last.id, rows, false)
        more     <-
          ZIO.foreach((3 to MergeRepository.MaxMerged).toList)(n =>
            account(testUser, Title.assume(s"More $n"))
          )
        _ <- ZIO.foreachDiscard(more)(budgetAccount =>
               services.merges.mergeBudgetAccounts(testUser, budgetAccount.id, last.id, false)
             )
        tooMany <- account(testUser, Title("One too many"))
        refused <- services.merges.mergeBudgetAccounts(testUser, tooMany.id, last.id, false).flip
        // Nor the other way round, which would take all of them along
        turned <- services.merges.mergeBudgetAccounts(testUser, last.id, tooMany.id, false).flip
      } yield assertTrue(
        again.imported == 0,
        refused == BudgetError.Invalid("at most 20 accounts can be merged into one"),
        turned == refused
      )
    },
    test("accounts in different currencies are refused") {
      val testUser = newUser
      for {
        services <- module
        dollars  <- account(testUser, Title("Dollars"))
        euros    <- account(testUser, Title("Euros"), 0, CurrencyCode.EUR)
        refused  <- services.merges.mergeBudgetAccounts(testUser, euros.id, dollars.id, true).flip
      } yield assertTrue(
        refused == BudgetError.Invalid("accounts in different currencies can't be merged")
      )
    },
    test("neither side can be somebody else's, also not of an account that they share") {
      val (testUser, other) = (newUser, newUser)
      for {
        services      <- module
        mine          <- account(testUser, Title("Mine"))
        theirs        <- account(other, Title("Theirs"))
        _             <- services.money.shareBudgetAccount(other, theirs.id, testUser)
        _             <- services.money.acceptInvitation(testUser, theirs.id)
        myCategory    <- category(testUser, Title("Eating"))
        theirCategory <- category(other, Title("Eating"))
        myPayee       <-
          services.money.createPayee(testUser, CreatePayeeRequest(Title("Cafe"), None, None))
        theirPayee <-
          services.money.createPayee(other, CreatePayeeRequest(Title("Cafe"), None, None))
        myTag        <- services.money.createTag(testUser, Title("trip"))
        theirTag     <- services.money.createTag(other, Title("trip"))
        merges        = services.merges
        budgetErrors <- ZIO.foreach(
                          List(
                            merges.mergeBudgetAccounts(testUser, mine.id, theirs.id, true),
                            merges.mergeBudgetAccounts(testUser, theirs.id, mine.id, true),
                            merges.mergeCategories(testUser, myCategory.id, theirCategory.id),
                            merges.mergeCategories(testUser, theirCategory.id, myCategory.id),
                            merges.mergePayees(testUser, myPayee.id, theirPayee.id),
                            merges.mergePayees(testUser, theirPayee.id, myPayee.id),
                            merges.mergeTags(testUser, myTag.id, theirTag.id),
                            merges.mergeTags(testUser, theirTag.id, myTag.id)
                          )
                        )(_.flip)
      } yield assertTrue(
        budgetErrors == List(
          BudgetError.BudgetAccountNotFound(theirs.id),
          BudgetError.BudgetAccountNotFound(theirs.id),
          BudgetError.CategoryNotFound(theirCategory.id),
          BudgetError.CategoryNotFound(theirCategory.id),
          BudgetError.PayeeNotFound(theirPayee.id),
          BudgetError.PayeeNotFound(theirPayee.id),
          BudgetError.TagNotFound(theirTag.id),
          BudgetError.TagNotFound(theirTag.id)
        )
      )
    },
    test("two merges at once, each into the other: one of the two stays") {
      val testUser = newUser
      for {
        services                     <- module
        one                          <- account(testUser, Title("One"), 100)
        two                          <- account(testUser, Title("Two"), 10)
        (forwardMerge, reverseMerge) <-
          services.merges.mergeBudgetAccounts(testUser, one.id, two.id, true).either <&>
            services.merges.mergeBudgetAccounts(testUser, two.id, one.id, true).either
        accounts <- services.money.budgetAccounts(testUser)
        after    <- balances(testUser)
      } yield assertTrue(
        List(forwardMerge, reverseMerge).count(_.isRight) == 1,
        accounts.size == 1,
        after.netWorthMinor == 110L
      )
    }
  ).provide(TestServices.budget)

}
