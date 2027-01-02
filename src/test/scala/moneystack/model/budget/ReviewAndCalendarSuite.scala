package moneystack.model.budget

import java.time.{Instant, LocalDate}
import java.util.UUID

import zio.json.*
import zio.json.ast.Json

import moneystack.model.{Frequency, Period, Title}
import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.model.portfolio.LiabilityId
import moneystack.repository.codecs.budget.TrashJson
import moneystack.service.budget.{OwnedEntities, TransactionDrafts}
import Fixtures.*

/**
  * Filters, default and split tags, split refunds, archived categories, transfer matching, moved
  * dates and the calendar.
  */
class ReviewAndCalendarSuite extends munit.FunSuite {

  private val usd            = CurrencyCode.USD
  private val eur            = CurrencyCode.EUR
  private val checking       = budgetAccount(opening = 10_000)
  private val savings        = budgetAccount(budgetAccountKind = BudgetAccountKind.Savings)
  private val euros          = budgetAccount(currency = eur)
  private val budgetAccounts = List(checking, savings, euros).map(a => a.id -> a).toMap
  private val fx             = FxTable(List(FxQuote(eur, usd, date(1, 1), BigDecimal(2))))
  private val food           = category("Food")
  private val fun            = category("Fun")
  private val salary         = category("Salary", CategoryKind.Income)

  private def tag(name: Title) = Tag(TagId.assume(UUID.randomUUID()), owner, name)
  private val work             = tag(Title("work"))
  private val trip             = tag(Title("trip"))

  private val tagged = food.copy(defaultTags = List(work.id))

  private val out =
    transaction(checking, TransactionKind.Expense, 5_000, date(3, 1), title = "To savings")

  private val monthly =
    recurringTransaction(Frequency.Monthly, date(1, 30))
      .copy(budgetAccountId = checking.id, amountMinor = 6_000)

  private def id = TransactionId.assume(UUID.randomUUID())

  // ---- filter ----

  private val all = TransactionFilter(None, None, None, date(1, 1), date(12, 31), 100)

  private def select(transactionFilter: TransactionFilter, transactions: List[Transaction]) =
    InMemoryReports
      .select(transactionFilter, transactions, budgetAccounts, fx)
      .map(_.map(_.id).toSet)

  test("search finds an exact amount, however it is written") {
    val exact   = transaction(checking, TransactionKind.Expense, 123_456, date(1, 2))
    val rounded = transaction(checking, TransactionKind.Expense, 123_400, date(1, 2))
    List("1234.56", "$1,234.56", "1.234,56", "-1234.56").foreach(q =>
      assertEquals(
        select(all.copy(search = Some(q)), List(exact, rounded)),
        Right(Set(exact.id)),
        q
      )
    )
    assertEquals(
      select(all.copy(search = Some("1234")), List(exact, rounded)),
      Right(Set(rounded.id)),
      "exact, not a prefix"
    )
  }

  test("amount limits compare in the asked currency, and a missing rate is an error") {
    val dollars      = transaction(checking, TransactionKind.Expense, 1_500, date(1, 2))
    val inEuros      = transaction(euros, TransactionKind.Expense, 1_000, date(1, 2)) // 2,000 cents in USD
    val transactions = List(dollars, inEuros)
    assertEquals(
      select(all.copy(minAmountMinor = Some(1_800), currency = Some(usd)), transactions),
      Right(Set(inEuros.id))
    )
    assertEquals(
      select(all.copy(minAmountMinor = Some(1_200)), transactions),
      Right(Set(dollars.id)),
      "without a currency, each in its own"
    )
    assertEquals(
      select(all.copy(maxAmountMinor = Some(1), currency = Some(CurrencyCode.GBP)), transactions),
      Left(BudgetError.MissingFxRate(usd, CurrencyCode.GBP))
    )
  }

  test("tags include and exclude, on splits too") {
    val onTx =
      transaction(checking, TransactionKind.Expense, 100, date(1, 2)).copy(tags = List(work.id))
    val onSplit = transaction(
      checking,
      TransactionKind.Expense,
      100,
      date(1, 2),
      splits = List(Split(food.id, 100, None, List(trip.id)))
    )
    val noTransaction = transaction(checking, TransactionKind.Expense, 100, date(1, 2))
    val transactions  = List(onTx, onSplit, noTransaction)
    assertEquals(select(all.copy(tags = List(trip.id)), transactions), Right(Set(onSplit.id)))
    assertEquals(
      select(all.copy(excludedTags = List(trip.id, work.id)), transactions),
      Right(Set(noTransaction.id))
    )
  }

  // ---- drafts ----

  private def owned(
      purchases: List[Transaction] = Nil,
      categories: List[Category] = List(food, fun, salary)
  ) =
    OwnedEntities(
      List(checking, savings, euros),
      categories,
      Nil,
      List(work, trip),
      Nil,
      Nil,
      purchases
    )

  private def transactionToSave(transactionKind: TransactionKind, amount: Long) =
    SaveTransaction(
      checking.id,
      transactionKind,
      amount,
      date(2, 1),
      Title("Shop"),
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

  private def draft(
      saveTransaction: SaveTransaction,
      ownedEntities: OwnedEntities = owned(),
      old: Option[Transaction] = None
  ) =
    TransactionDrafts.transaction(
      owner,
      id,
      saveTransaction,
      ownedEntities,
      Instant.EPOCH,
      old
    )

  test("a new transaction starts with its category's default tags, unless it names its own") {
    val ownedEntities   = owned(categories = List(tagged, fun))
    val saveTransaction =
      transactionToSave(TransactionKind.Expense, 100).copy(categoryId = Some(food.id))
    assertEquals(draft(saveTransaction, ownedEntities).map(_.tags), Right(List(work.id)))
    assertEquals(
      draft(saveTransaction.copy(tags = Some(Nil)), ownedEntities).map(_.tags),
      Right(Nil)
    )
    val saveSplitTransaction = transactionToSave(TransactionKind.Expense, 100)
      .copy(splits = Some(List(Split(food.id, 60, None), Split(fun.id, 40, None))))
    assertEquals(
      draft(saveSplitTransaction, ownedEntities).map(t => (t.tags, t.splits.map(_.tags))),
      Right((Nil, List(List(work.id), Nil)))
    )
  }

  test("an edit doesn't bring removed default tags back") {
    val old = transaction(checking, TransactionKind.Expense, 100, date(2, 1), Some(food))
    assertEquals(
      draft(
        transactionToSave(TransactionKind.Expense, 100).copy(categoryId = Some(food.id)),
        owned(categories = List(tagged)),
        Some(old)
      ).map(_.tags),
      Right(Nil)
    )
  }

  test("refused: an archived category on a new transaction; an edit may keep it") {
    val ownedEntities   = owned(categories = List(food.copy(archived = true)))
    val saveTransaction =
      transactionToSave(TransactionKind.Expense, 100).copy(categoryId = Some(food.id))
    assertEquals(
      draft(saveTransaction, ownedEntities).map(_.categoryId),
      Left(BudgetError.Invalid("category Food is archived"))
    )
    assertEquals(
      draft(
        saveTransaction,
        ownedEntities,
        Some(transaction(checking, TransactionKind.Expense, 100, date(2, 1), Some(food)))
      )
        .map(_.categoryId),
      Right(Some(food.id))
    )
  }

  test("a rule doesn't put anything in an archived category") {
    val rule = Rule(
      RuleId.assume(UUID.randomUUID()),
      owner,
      Title("Food"),
      1,
      enabled = true,
      matchAll = true,
      List(RuleCondition.Kind(TransactionKind.Expense)),
      List(Action.SetCategory(food.id), Action.AddTags(List(trip.id))),
      0L,
      Instant.EPOCH
    )
    val ownedEntities =
      owned(categories = List(food.copy(archived = true))).copy(rules = List(rule))
    assertEquals(
      draft(transactionToSave(TransactionKind.Expense, 100), ownedEntities).map(t =>
        (t.categoryId, t.tags)
      ),
      Right((None, List(trip.id)))
    )
  }

  test("one refund can cover several purchases, each lowering its own category and tags") {
    val meal   = transaction(checking, TransactionKind.Expense, 5_000, date(2, 1), Some(food))
    val ticket = transaction(checking, TransactionKind.Expense, 3_000, date(2, 1), Some(fun))
    val splits = List(
      Split(food.id, 1_000, None, List(work.id), Some(meal.id)),
      Split(fun.id, 500, None, Nil, Some(ticket.id)),
      Split(salary.id, 200, None)
    )
    val refund =
      draft(
        transactionToSave(TransactionKind.Income, 1_700).copy(splits = Some(splits)),
        owned(List(meal, ticket))
      )
        .fold(e => fail(e.toString), identity)
    val entries = InMemoryReports
      .entries(List(meal, ticket, refund), budgetAccounts, fx, usd)
      .fold(e => fail(e.toString), _.map((_, entry) => entry))
    val february = Period(date(2, 1), date(2, 28))
    assertEquals(
      Reports
        .byCategory(entries, february, CategoryKind.Expense, List(food, fun, salary))
        .map(c => c.name -> c.amountMinor),
      List("Food" -> 4_000L, "Fun" -> 2_500L)
    )
    assertEquals(Reports.summary(entries, february, usd, 1).incomeMinor, 200L)
    assertEquals(
      Reports.byTag(entries, february, List(work)).map(_.amountMinor),
      List(-1_000L),
      "the tag covers only its split"
    )

    val withoutMeal =
      InMemoryReports.entries(
        List(meal.copy(excludeFromStats = true), ticket, refund),
        budgetAccounts,
        fx,
        usd
      )
    assertEquals(
      withoutMeal.map(es =>
        Reports.summary(es.map((_, entry) => entry), february, usd, 2).expenseMinor
      ),
      Right(2_500L),
      "nor does the refund of an excluded purchase count"
    )
  }

  test("refused: a split that refunds someone else's purchase, or an expense that refunds") {
    val splits  = List(Split(food.id, 100, None, Nil, Some(id)))
    val refusal = BudgetError.Invalid("refundOf must be one of your expenses")
    assertEquals(
      draft(transactionToSave(TransactionKind.Income, 100).copy(splits = Some(splits))),
      Left(refusal)
    )
    val ownTransaction = transaction(checking, TransactionKind.Expense, 100, date(2, 1), Some(food))
    assertEquals(
      draft(
        transactionToSave(TransactionKind.Expense, 100)
          .copy(splits = Some(List(Split(food.id, 100, None, Nil, Some(ownTransaction.id))))),
        owned(List(ownTransaction))
      ),
      Left(BudgetError.Invalid("a refund is income"))
    )
  }

  test("trash written before a field existed still comes back") {
    import TrashJson.given
    val expense = transaction(
      checking,
      TransactionKind.Expense,
      100,
      date(2, 1),
      splits = List(Split(food.id, 100, None))
    )

    def without(names: String*)(json: Json): Json = json match {
      case Json.Obj(fields) => Json.Obj(fields.filterNot((name, _) => names.contains(name)))
      case other            => other
    }
    val old =
      without("needsReview", "toImportKey")(expense.toJsonAST.fold(fail(_), identity)) match {
        case Json.Obj(fields) =>
          Json.Obj(fields.map {
            case ("splits", Json.Arr(parts)) =>
              "splits" -> Json.Arr(parts.map(without("tags", "refundOf")))
            case field => field
          })
        case other => other
      }
    val oldText = old.toJson
    assert(!oldText.contains("needsReview"))
    assertEquals(oldText.fromJson[Transaction], Right(expense))
    assertEquals(moneystack.model.JsonCodecs.readStored[Transaction](oldText), Right(expense))
    val current = com.github.plokhotnyuk.jsoniter_scala.core.writeToString(expense)
    assertEquals(current.fromJson[Transaction], Right(expense))
  }

  // ---- transfers ----

  private def suggest(
      transactions: List[Transaction],
      rejected: Set[(TransactionId, TransactionId)] = Set.empty,
      minScore: Int = 0
  ) =
    Transfers.suggest(
      transactions.map(t =>
        TransferCandidate(t.id, t.budgetAccountId, t.kind, t.amountMinor, t.date)
      ),
      budgetAccounts,
      fx,
      rejected,
      minScore
    )

  test("the closest income of the same amount in another account is suggested, once") {
    val sameDay           = transaction(savings, TransactionKind.Income, 5_000, date(3, 1))
    val laterTransaction  = transaction(savings, TransactionKind.Income, 5_000, date(3, 3))
    val secondTransaction = transaction(checking, TransactionKind.Expense, 5_000, date(3, 1))
    assertEquals(
      suggest(List(out, laterTransaction, sameDay)).map(m => (m.income.id, m.score)),
      List((sameDay.id, 100))
    )
    assertEquals(
      suggest(List(out, secondTransaction, sameDay, laterTransaction)).map(_.score),
      List(100, 88),
      "no transaction is used twice"
    )
    assertEquals(suggest(List(out, laterTransaction), minScore = 90), Nil)
  }

  test("thousands of equal amounts on one day don't fill the memory") {
    // 25 million possible pairs. The newest are still found
    val many =
      List
        .fill(5_000)(List(out, transaction(savings, TransactionKind.Income, 5_000, date(3, 1))))
        .flatten
    val foundSuggestions =
      suggest(many.map(t => t.copy(id = TransactionId.assume(java.util.UUID.randomUUID))))
    assert(foundSuggestions.nonEmpty)
    assertEquals(foundSuggestions.map(_.expense.id).distinct.size, foundSuggestions.size)
  }

  test("not suggested: another amount, the same account, too many days apart, a rejected pair") {
    val income = transaction(savings, TransactionKind.Income, 5_000, date(3, 1))
    assertEquals(
      suggest(List(out, transaction(savings, TransactionKind.Income, 4_999, date(3, 1)))),
      Nil
    )
    assertEquals(
      suggest(List(out, transaction(checking, TransactionKind.Income, 5_000, date(3, 1)))),
      Nil
    )
    assertEquals(
      suggest(List(out, transaction(savings, TransactionKind.Income, 5_000, date(3, 7)))),
      Nil
    )
    assertEquals(suggest(List(out, income), Set((out.id, income.id))), Nil)
  }

  test("between currencies the amount may be a little off the day's rate") {
    assertEquals(
      suggest(List(out, transaction(euros, TransactionKind.Income, 2_475, date(3, 1))))
        .map(_.score),
      List(85),
      "1% off"
    )
    assertEquals(
      suggest(List(out, transaction(euros, TransactionKind.Income, 2_400, date(3, 1)))),
      Nil,
      "4% off"
    )
  }

  test(
    "merging keeps both import keys; income turned into a transfer leaves from the other account"
  ) {
    val income =
      transaction(savings, TransactionKind.Income, 5_000, date(3, 2))
        .copy(importKey = Some("in"), needsReview = true)
    val merged = Transfers.merge(out.copy(importKey = Some("out")), income, Set.empty)
    assertEquals(
      merged.map(t =>
        (t.id, t.kind, t.toBudgetAccountId, t.toAmountMinor, t.importKey, t.toImportKey)
      ),
      Right(
        (out.id, TransactionKind.Transfer, Some(savings.id), Some(5_000L), Some("out"), Some("in"))
      )
    )
    val converted = Transfers.withBudgetAccount(income, checking, budgetAccounts, Set.empty)
    assertEquals(
      converted.map(t =>
        (t.budgetAccountId, t.toBudgetAccountId, t.importKey, t.toImportKey, t.needsReview)
      ),
      Right((checking.id, Some(savings.id), None, Some("in"), false))
    )
  }

  test("what can't become a transfer says why") {
    def why(
        transaction: Transaction,
        otherBudgetAccount: BudgetAccount = savings,
        refunded: Set[TransactionId] = Set.empty
    ) =
      Transfers
        .withBudgetAccount(transaction, otherBudgetAccount, budgetAccounts, refunded)
        .left
        .toOption
    assertEquals(why(out, checking), Some(NotATransfer.SameBudgetAccount))
    assertEquals(why(out, euros), Some(NotATransfer.OtherCurrency))
    assertEquals(why(out, refunded = Set(out.id)), Some(NotATransfer.Refund))
    assertEquals(
      why(out.copy(splits = List(Split(food.id, 5_000, None)))),
      Some(NotATransfer.HasSplits)
    )
    assertEquals(
      why(
        transaction(
          checking,
          TransactionKind.Transfer,
          1,
          date(3, 1),
          toBudgetAccount = Some(savings)
        )
      ),
      Some(NotATransfer.AlreadyTransfer)
    )
  }

  // ---- recurring transactions ----

  test("last day of the month, whatever its length") {
    val recurringTransaction = monthly.copy(startDate = date(1, 15), lastDayOfMonth = true)
    assertEquals(
      (0 to 3).toList.flatMap(Periods.due(recurringTransaction, _)),
      List(date(1, 31), date(2, 28), date(3, 31), date(4, 30))
    )
  }

  test("a moved date changes one occurrence, and keeps the date that identifies it") {
    val recurringTransaction =
      monthly.copy(startDate = date(1, 10), nextIndex = 1, movedTo = Some(date(2, 6)))
    assertEquals(Periods.nextDue(recurringTransaction), Some(date(2, 6)))
    assertEquals(Periods.scheduled(recurringTransaction, 1), Some(date(2, 10)))
    assertEquals(
      Periods
        .occurrences(recurringTransaction, date(1, 1), date(3, 31))
        .map((_, occurrenceDate) => occurrenceDate),
      List(date(2, 6), date(3, 10))
    )
    assertEquals(Periods.nextDue(recurringTransaction.advanced), Some(date(3, 10)))
    val Some((day, transaction)) =
      TransactionDrafts.payment(
        recurringTransaction,
        id,
        None,
        None,
        Nil,
        auto = true,
        Instant.EPOCH
      ): @unchecked
    assertEquals(
      (day, transaction.date, transaction.dueDate, transaction.needsReview),
      (date(2, 10), date(2, 6), Some(date(2, 10)), true)
    )
  }

  test("refused: moving a payment past the ones around it") {
    val recurringTransaction = monthly.copy(startDate = date(1, 10), nextIndex = 1)
    assertEquals(
      List(date(1, 10), date(1, 11), date(3, 9), date(3, 10))
        .map(Periods.canMoveTo(recurringTransaction, _)),
      List(false, true, true, false)
    )
  }

  // ---- calendar ----

  private def calendar(
      from: LocalDate,
      to: LocalDate,
      recurringTransactions: List[RecurringTransaction],
      today: LocalDate,
      moves: List[(BudgetAccountId, LocalDate, Long)] = Nil,
      loanPayments: List[CalendarLoanPayment] = Nil
  ) =
    Calendars
      .build(
        List(checking, euros),
        moves,
        recurringTransactions,
        Nil,
        Map.empty,
        Period(from, to),
        today,
        fx,
        usd,
        loanPayments
      )
      .fold(e => fail(e.toString), identity)

  test("the balance follows what happened, then what is planned, and warns before a cash account goes below zero") {
    // 100.00 to start with, 10.00 spent on the 2nd, 60.00 due on the 10th of each month.
    val recurringTransaction = monthly.copy(startDate = date(3, 10))
    val forecast             = calendar(
      date(3, 1),
      date(4, 30),
      List(recurringTransaction),
      today = date(3, 5),
      moves = List((checking.id, date(3, 2), -1_000L))
    )
    val balances = forecast.days.map(x => x.date -> x.balanceMinor).toMap
    assertEquals(
      List(date(3, 1), date(3, 2), date(3, 9), date(3, 10), date(4, 9), date(4, 10)).map(balances),
      List(10_000L, 9_000L, 9_000L, 3_000L, 3_000L, -3_000L)
    )
    assertEquals(
      forecast.lowBalances.map(l =>
        (l.budgetAccountId, l.date, l.balanceMinor, l.causedBy.map(_.due))
      ),
      List((checking.id, date(4, 10), -3_000L, Some(date(4, 10))))
    )
    assertEquals(
      (forecast.expectedExpenseMinor, forecast.closingBalanceMinor),
      (12_000L, -3_000L)
    )
  }

  test("an overdue payment counts tomorrow, a long overdue one doesn't, and today's balance is left alone") {
    val recurringTransaction = monthly.copy(startDate = date(3, 3), maxOccurrences = Some(1))
    assertEquals(
      calendar(date(3, 4), date(3, 6), List(recurringTransaction), today = date(3, 4)).days
        .map(_.balanceMinor),
      List(10_000L, 4_000L, 4_000L)
    )
    assertEquals(
      calendar(date(5, 4), date(5, 6), List(recurringTransaction), today = date(5, 4)).days
        .map(_.balanceMinor),
      List(10_000L, 10_000L, 10_000L)
    )
  }

  test("a calendar that starts later still counts the payments before it") {
    val recurringTransaction = monthly.copy(startDate = date(3, 10), maxOccurrences = Some(1))
    assertEquals(
      calendar(date(4, 1), date(4, 2), List(recurringTransaction), today = date(3, 5)).days
        .map(_.balanceMinor),
      List(4_000L, 4_000L)
    )
  }

  private def loanPayment(due: LocalDate, amount: Long, currency: CurrencyCode = usd) =
    CalendarLoanPayment(LiabilityId.assume(UUID.randomUUID()), Title("Car"), due, amount, currency)

  test("a loan payment lowers the balance of all accounts, but isn't a warning about one of them") {
    val payments = List(loanPayment(date(3, 5), 4_000), loanPayment(date(3, 7), 10_000, eur))
    val forecast =
      calendar(date(3, 4), date(3, 8), Nil, today = date(3, 5), loanPayments = payments)
    assertEquals(
      forecast.days.map(day => (day.balanceMinor, day.loanPayments.map(_.amountMinor))),
      List(
        (10_000L, Nil),
        // Due today: it counts tomorrow, as a scheduled payment does
        (10_000L, List(4_000L)),
        (6_000L, Nil),
        // 100.00 EUR at 2
        (-14_000L, List(10_000L)),
        (-14_000L, Nil)
      )
    )
    assertEquals(forecast.lowBalances, Nil)
    assertEquals(
      (forecast.expectedExpenseMinor, forecast.closingBalanceMinor),
      (24_000L, -14_000L)
    )
  }

  test(
    "a loan payment before a calendar that starts later is in its balance, not in its expenses"
  ) {
    val forecast = calendar(
      date(4, 1),
      date(4, 2),
      Nil,
      today = date(3, 5),
      loanPayments = List(loanPayment(date(3, 10), 4_000))
    )
    assertEquals(forecast.days.map(_.balanceMinor), List(6_000L, 6_000L))
    assertEquals(forecast.expectedExpenseMinor, 0L)
  }

  test("an account already below zero isn't warned about again") {
    val recurringTransaction = monthly.copy(startDate = date(3, 10))
    assertEquals(
      calendar(
        date(3, 1),
        date(3, 31),
        List(recurringTransaction),
        today = date(3, 5),
        moves = List((checking.id, date(3, 2), -20_000L))
      ).lowBalances,
      Nil
    )
  }

}
