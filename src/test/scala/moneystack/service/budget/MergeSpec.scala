package moneystack.service.budget

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.budget.{
  Filter,
  NewBudget,
  NewBudgetAccount,
  NewCategory,
  NewPayee,
  NewRecurringTransaction,
  NewRejectedRecurringTransaction,
  NewRule,
  NewTransaction
}
import moneystack.http.response.budget.Balances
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

  given CanEqual[MergeReport, MergeReport]     = CanEqual.derived
  given CanEqual[CategoryLimit, CategoryLimit] = CanEqual.derived
  given CanEqual[Category, Category]           = CanEqual.derived
  given CanEqual[Balances, Balances]           = CanEqual.derived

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
      NewBudgetAccount(name, BudgetAccountKind.Checking, currency, Some(opening))
    )
  )

  private def newTransaction(
      budgetAccount: BudgetAccount,
      amountMinor: Long,
      kind: TransactionKind = TransactionKind.Expense
  ) = NewTransaction(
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
      _.money.createCategory(owner, NewCategory(name, CategoryKind.Expense, parent.map(_.id), None))
    )

  private def budget(name: Title) = NewBudget(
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

  private def recurring(budgetAccount: BudgetAccount) = NewRecurringTransaction(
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
    NewRule(Title("Rule"), None, None, conditions, actions)

  private val anyTitle =
    RuleCondition.Text(TextField.Title, TextOperator.ContainsAny, List("nothing has this"))

  private def balances(owner: Subject) =
    module.flatMap(_.insights.balances(owner, LocalDate.of(2026, 12, 31), usd))

  def spec = suite("merging, over Postgres")(
    test("a category: transactions, splits, plans, limits, rules and the trash follow") {
      val me = newUser
      for {
        services <- module
        main     <- account(me, Title("Main"))
        food     <- category(me, Title("Eating"))
        goes     <- category(me, Title("Eating out"))
        other    <- category(me, Title("Something else"))
        child    <- category(me, Title("Lunch"), Some(goes))
        payee    <- services.money.createPayee(me, NewPayee(Title("Cafe"), None, Some(goes.id)))
        plain    <- services.money.addTransaction(
                   me,
                   newTransaction(main, 100).copy(categoryId = Some(goes.id))
                 )
        split <- services.money.addTransaction(
                   me,
                   newTransaction(main, 300).copy(splits =
                     Some(List(Split(goes.id, 100, None), Split(other.id, 200, None)))
                   )
                 )
        untouched <- services.money.addTransaction(
                       me,
                       newTransaction(main, 50).copy(categoryId = Some(other.id))
                     )
        deleted <- services.money.addTransaction(
                     me,
                     newTransaction(main, 70).copy(categoryId = Some(goes.id))
                   )
        _ <- services.money.deleteTransaction(me, deleted.id)
        _ <- services.plans.createRecurringTransaction(
               me,
               recurring(main).copy(categoryId = Some(goes.id))
             )
        limits <- services.plans.createBudget(
                    me,
                    budget(Title("Both")).copy(
                      categoryIds = Some(List(food.id, goes.id)),
                      categoryLimits =
                        Some(List(CategoryLimit(food.id, 100), CategoryLimit(goes.id, 200)))
                    )
                  )
        half <- services.plans.createBudget(
                  me,
                  budget(Title("Half")).copy(
                    categoryIds = Some(List(goes.id)),
                    excludedCategoryIds = Some(List(food.id, other.id))
                  )
                )
        without <- services.plans.createBudget(
                     me,
                     budget(Title("Without")).copy(excludedCategoryIds = Some(List(goes.id)))
                   )
        _            <- services.money.createRule(me, rule(List(anyTitle), List(Action.SetCategory(goes.id))))
        report       <- services.merges.mergeCategories(me, goes.id, food.id)
        transactions <- services.money.transactions(me, everything)
        categories   <- services.money.categories(me)
        payees       <- services.money.payees(me)
        rules        <- services.money.rules(me)
        trashed      <- services.money.trash(me)
        planned      <- services.plans.recurringTransactions(me)
        budgetViews  <- services.plans.budgets(me, date(10))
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
      val me = newUser
      for {
        services  <- module
        _         <- account(me, Title("Main"))
        parent    <- category(me, Title("Parent"))
        child     <- category(me, Title("Child"), Some(parent))
        top       <- category(me, Title("Top"))
        below     <- category(me, Title("Below"), Some(top))
        archived  <- category(me, Title("Old"))
        _         <- services.money.setCategoryArchived(me, archived.id, true)
        income    <- services.money.categories(me).map(_.find(_.kind == CategoryKind.Income).get)
        before    <- services.money.categories(me)
        itself    <- services.merges.mergeCategories(me, top.id, top.id).flip
        ownChild  <- services.merges.mergeCategories(me, parent.id, child.id).flip
        tooDeep   <- services.merges.mergeCategories(me, parent.id, below.id).flip
        otherKind <- services.merges.mergeCategories(me, top.id, income.id).flip
        toOld     <- services.merges.mergeCategories(me, top.id, archived.id).flip
        after     <- services.money.categories(me)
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
      val me = newUser
      for {
        services <- module
        main     <- account(me, Title("Main"))
        food     <- category(me, Title("Eating"))
        into     <- services.money.createPayee(me, NewPayee(Title("Cafe"), Some(List("CAFE 1")), None))
        goes     <- services.money.createPayee(
                  me,
                  NewPayee(Title("Coffee Shop"), Some(List("CAFE 1", "COFFEE LTD")), Some(food.id))
                )
        paid <-
          services.money.addTransaction(me, newTransaction(main, 100).copy(payeeId = Some(goes.id)))
        _ <- services.plans.createRecurringTransaction(
               me,
               recurring(main).copy(payeeId = Some(goes.id))
             )
        rejected = (payeeId: PayeeId, amountMinor: Long) =>
                     services.plans.rejectRecurringTransaction(
                       me,
                       NewRejectedRecurringTransaction(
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
               me,
               rule(
                 List(RuleCondition.Payee(true, List(into.id, goes.id))),
                 List(Action.SetPayee(goes.id))
               )
             )
        report       <- services.merges.mergePayees(me, goes.id, into.id)
        payees       <- services.money.payees(me)
        transactions <- services.money.transactions(me, everything)
        rules        <- services.money.rules(me)
        planned      <- services.plans.recurringTransactions(me)
        rejections   <- services.plans.rejectedRecurringTransactions(me)
        next         <- services.money
                  .addTransaction(me, newTransaction(main, 200).copy(title = Title("COFFEE LTD")))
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
      val me = newUser
      for {
        services <- module
        main     <- account(me, Title("Main"))
        food     <- category(me, Title("Eating"))
        into     <- services.money.createTag(me, Title("trip"))
        goes     <- services.money.createTag(me, Title("travel"))
        other    <- services.money.createTag(me, Title("other"))
        both     <- services.money.addTransaction(
                  me,
                  newTransaction(main, 100).copy(tags = Some(List(goes.id, other.id, into.id)))
                )
        one <- services.money.addTransaction(
                 me,
                 newTransaction(main, 100).copy(tags = Some(List(other.id, goes.id)))
               )
        split <- services.money.addTransaction(
                   me,
                   newTransaction(main, 100).copy(splits =
                     Some(List(Split(food.id, 100, None, List(goes.id, into.id))))
                   )
                 )
        deleted <- services.money.addTransaction(
                     me,
                     newTransaction(main, 100).copy(tags = Some(List(goes.id, into.id)))
                   )
        _ <- services.money.deleteTransaction(me, deleted.id)
        _ <- services.money.setDefaultTags(me, food.id, List(goes.id, into.id), false)
        _ <-
          services.money.createRule(me, rule(List(anyTitle), List(Action.AddTags(List(goes.id)))))
        report       <- services.merges.mergeTags(me, goes.id, into.id)
        restored     <- services.money.restoreTransaction(me, deleted.id)
        transactions <- services.money.transactions(me, everything)
        tags         <- services.money.tags(me)
        categories   <- services.money.categories(me)
        rules        <- services.money.rules(me)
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
      val me   = newUser
      val rows = "date,title,amount\n2026-01-03,Shop,-5\n"
      for {
        services <- module
        into     <- account(me, Title("Main"), 1_000)
        goes     <- account(me, Title("Main again"), 50)
        savings  <- account(me, Title("Savings"))
        _        <- services.money.importStatement(me, into.id, rows, false)
        _        <- services.money.importStatement(me, goes.id, rows + "2026-01-04,Cinema,-7\n", false)
        _        <- services.money.addTransaction(me, transfer(goes, savings, 20, 20))
        _        <- services.money.addTransaction(me, transfer(savings, goes, 3, 3))
        deleted  <- services.money.addTransaction(me, newTransaction(goes, 400))
        _        <- services.money.deleteTransaction(me, deleted.id)
        _        <- services.plans.createRecurringTransaction(me, recurring(goes))
        planned  <- services.plans.createBudget(
                     me,
                     budget(Title("B")).copy(budgetAccountIds = Some(List(into.id, goes.id)))
                   )
        _ <- services.money.createRule(
               me,
               rule(
                 List(RuleCondition.BudgetAccount(true, List(goes.id))),
                 List(Action.ExcludeFromStats)
               )
             )
        before       <- balances(me)
        report       <- services.merges.mergeBudgetAccounts(me, goes.id, into.id, false)
        after        <- balances(me)
        accounts     <- services.money.budgetAccounts(me)
        transactions <- services.money.transactions(me, everything)
        rules        <- services.money.rules(me)
        recurring    <- services.plans.recurringTransactions(me)
        budgets      <- services.plans.budgets(me, date(10))
        imports      <- services.money.imports(me)
        again        <- services.money.importStatement(me, into.id, rows + "2026-01-04,Cinema,-7\n", false)
        restored     <- services.money.restoreTransaction(me, deleted.id)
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
      val me = newUser
      for {
        services <- module
        into     <- account(me, Title("Main"), 1_000)
        goes     <- account(me, Title("Main again"))
        // One of them had a fee of 5, which is still gone afterwards
        _            <- services.money.addTransaction(me, transfer(into, goes, 105, 100))
        _            <- services.money.addTransaction(me, transfer(goes, into, 30, 30))
        trashed      <- services.money.addTransaction(me, transfer(into, goes, 1, 1))
        _            <- services.money.deleteTransaction(me, trashed.id)
        before       <- balances(me)
        refused      <- services.merges.mergeBudgetAccounts(me, goes.id, into.id, false).flip
        kept         <- services.money.transactions(me, everything)
        unchanged    <- balances(me)
        report       <- services.merges.mergeBudgetAccounts(me, goes.id, into.id, true)
        after        <- balances(me)
        transactions <- services.money.transactions(me, everything)
        trash        <- services.money.trash(me)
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
      val me   = newUser
      val rows = "date,title,amount\n2026-01-03,Shop,-5\n"
      for {
        services <- module
        first    <- account(me, Title("First"))
        second   <- account(me, Title("Second"))
        last     <- account(me, Title("Last"))
        _        <- services.money.importStatement(me, first.id, rows, false)
        _        <- services.merges.mergeBudgetAccounts(me, first.id, second.id, false)
        _        <- services.merges.mergeBudgetAccounts(me, second.id, last.id, false)
        again    <- services.money.importStatement(me, last.id, rows, false)
        more     <-
          ZIO.foreach((3 to MergeRepository.MaxMerged).toList)(n =>
            account(me, Title.assume(s"More $n"))
          )
        _ <- ZIO.foreachDiscard(more)(budgetAccount =>
               services.merges.mergeBudgetAccounts(me, budgetAccount.id, last.id, false)
             )
        tooMany <- account(me, Title("One too many"))
        refused <- services.merges.mergeBudgetAccounts(me, tooMany.id, last.id, false).flip
        // Nor the other way round, which would take all of them along
        turned <- services.merges.mergeBudgetAccounts(me, last.id, tooMany.id, false).flip
      } yield assertTrue(
        again.imported == 0,
        refused == BudgetError.Invalid("at most 20 accounts can be merged into one"),
        turned == refused
      )
    },
    test("accounts in different currencies are refused") {
      val me = newUser
      for {
        services <- module
        dollars  <- account(me, Title("Dollars"))
        euros    <- account(me, Title("Euros"), 0, CurrencyCode.EUR)
        refused  <- services.merges.mergeBudgetAccounts(me, euros.id, dollars.id, true).flip
      } yield assertTrue(
        refused == BudgetError.Invalid("accounts in different currencies can't be merged")
      )
    },
    test("neither side can be somebody else's, also not of an account that they share") {
      val (me, other) = (newUser, newUser)
      for {
        services      <- module
        mine          <- account(me, Title("Mine"))
        theirs        <- account(other, Title("Theirs"))
        _             <- services.money.shareBudgetAccount(other, theirs.id, me)
        _             <- services.money.acceptInvitation(me, theirs.id)
        myCategory    <- category(me, Title("Eating"))
        theirCategory <- category(other, Title("Eating"))
        myPayee       <- services.money.createPayee(me, NewPayee(Title("Cafe"), None, None))
        theirPayee    <- services.money.createPayee(other, NewPayee(Title("Cafe"), None, None))
        myTag         <- services.money.createTag(me, Title("trip"))
        theirTag      <- services.money.createTag(other, Title("trip"))
        merges         = services.merges
        budgetErrors  <- ZIO.foreach(
                          List(
                            merges.mergeBudgetAccounts(me, mine.id, theirs.id, true),
                            merges.mergeBudgetAccounts(me, theirs.id, mine.id, true),
                            merges.mergeCategories(me, myCategory.id, theirCategory.id),
                            merges.mergeCategories(me, theirCategory.id, myCategory.id),
                            merges.mergePayees(me, myPayee.id, theirPayee.id),
                            merges.mergePayees(me, theirPayee.id, myPayee.id),
                            merges.mergeTags(me, myTag.id, theirTag.id),
                            merges.mergeTags(me, theirTag.id, myTag.id)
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
      val me = newUser
      for {
        services <- module
        one      <- account(me, Title("One"), 100)
        two      <- account(me, Title("Two"), 10)
        results  <- services.merges.mergeBudgetAccounts(me, one.id, two.id, true).either <&>
                     services.merges.mergeBudgetAccounts(me, two.id, one.id, true).either
        accounts <- services.money.budgetAccounts(me)
        after    <- balances(me)
      } yield assertTrue(
        List(results._1, results._2).count(_.isRight) == 1,
        accounts.size == 1,
        after.netWorthMinor == 110L
      )
    }
  ).provide(TestServices.budget)

}
