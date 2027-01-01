package moneystack.service.budget

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.http.request.budget.{
  CreateBudgetAccountRequest,
  CreateCategoryRequest,
  CreatePayeeRequest,
  CreateTransactionTemplateRequest,
  Filter,
  SaveTransactionRequest,
  UseTemplateRequest
}
import moneystack.model.{Period, Title}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxQuote}
import moneystack.testkit.{BudgetServices, JavaTimeEquality, TestServices}
import resourceserver.model.jose.Subject

/**
  * Templates, pivot tables, and files of banks, over Postgres.
  */
object TemplatesAndPivotSpec extends ZIOSpecDefault with JavaTimeEquality {

  private val usd                        = CurrencyCode.USD
  private val eur                        = CurrencyCode.EUR
  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private def newUser                    = Subject.assume(UUID.randomUUID().toString)
  private val quarter                    = Period(date(1, 1), date(3, 31))
  private val nothingElse                = UseTemplateRequest(None, None, None)

  private val module = ZIO.service[BudgetServices]

  private def account(owner: Subject, name: Title, currency: CurrencyCode = usd) =
    module.flatMap(
      _.money.createBudgetAccount(
        owner,
        CreateBudgetAccountRequest(name, BudgetAccountKind.Checking, currency, None)
      )
    )

  private def category(owner: Subject, name: Title, parent: Option[Category] = None) =
    module.flatMap(
      _.money.createCategory(
        owner,
        CreateCategoryRequest(name, CategoryKind.Expense, parent.map(_.id), None)
      )
    )

  private def spent(budgetAccount: BudgetAccount, amountMinor: Long, on: LocalDate) =
    SaveTransactionRequest(
      budgetAccount.id,
      TransactionKind.Expense,
      amountMinor,
      on,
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

  private def newTemplate(name: Title, budgetAccount: BudgetAccount) =
    CreateTransactionTemplateRequest(
      name,
      budgetAccount.id,
      TransactionKind.Expense,
      Some(450),
      Title("Coffee"),
      None,
      None,
      None,
      None,
      None
    )

  private def pivot(
      user: Subject,
      lines: PivotDimension,
      columns: PivotDimension,
      budgetAccountIds: Option[List[BudgetAccountId]] = None,
      period: Period = quarter
  ) = module.flatMap(
    _.insights.pivot(user, lines, columns, period, CategoryKind.Expense, usd, budgetAccountIds)
  )

  private def shown(pivotTable: PivotTable) =
    pivotTable.lines.map(line => (line.name, line.totalMinor, line.amountsMinor))

  private def columns(pivotTable: PivotTable) =
    pivotTable.columns.map(column => (column.name, column.totalMinor))

  def spec = suite("templates, pivot tables and statements, over Postgres")(
    test("a template makes a transaction, with what is different this time") {
      val testUser = newUser
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        food     <- category(testUser, Title("Eating"))
        tag      <- services.money.createTag(testUser, Title("work"))
        template <- services.templates.create(
                      testUser,
                      newTemplate(Title("Morning"), main)
                        .copy(categoryId = Some(food.id), tags = Some(List(tag.id)))
                    )
        usual   <- services.templates.use(testUser, template.id, nothingElse, date(2, 3))
        special <-
          services.templates
            .use(
              testUser,
              template.id,
              UseTemplateRequest(Some(date(1, 9)), Some(700), None),
              date(2, 3)
            )
        open <- services.templates
                  .create(testUser, newTemplate(Title("Any amount"), main).copy(amountMinor = None))
        refused <- services.templates.use(testUser, open.id, nothingElse, date(2, 3)).flip
        _       <- services.templates.delete(testUser, template.id)
        kept    <- services.money.transactions(
                  testUser,
                  Filter(None, None, None, date(1, 1), date(12, 31), 100)
                )
        left <- services.templates.list(testUser)
      } yield assertTrue(
        (usual.date, usual.amountMinor) == (date(2, 3), 450L),
        usual.categoryId.contains(food.id),
        usual.tags == List(tag.id),
        (special.date, special.amountMinor) == (date(1, 9), 700L),
        refused == BudgetError.Invalid("the template has no amount, so amountMinor is needed"),
        kept.size == 2,
        left.map(_.id) == List(open.id)
      )
    },
    test("a template is checked as a transaction is, and a name is there once") {
      val (testUser, other) = (newUser, newUser)
      for {
        services   <- module
        main       <- account(testUser, Title("Main"))
        euros      <- account(testUser, Title("Euros"), eur)
        theirs     <- account(other, Title("Theirs"))
        theirPayee <-
          services.money.createPayee(other, CreatePayeeRequest(Title("Cafe"), None, None))
        create   = services.templates.create(testUser, _)
        foreign <- create(newTemplate(Title("A"), theirs)).flip
        payee   <-
          create(newTemplate(Title("A"), main).copy(payeeId = Some(theirPayee.id))).flip
        zero    <- create(newTemplate(Title("A"), main).copy(amountMinor = Some(0))).flip
        noWhere <-
          create(newTemplate(Title("A"), main).copy(kind = TransactionKind.Transfer)).flip
        exchange <- create(
                      newTemplate(Title("Exchange"), main)
                        .copy(kind = TransactionKind.Transfer, toBudgetAccountId = Some(euros.id))
                    )
        unknownRate <- services.templates.use(testUser, exchange.id, nothingElse, date(1, 1)).flip
        exchanged   <-
          services.templates
            .use(testUser, exchange.id, UseTemplateRequest(None, None, Some(400)), date(1, 1))
        again    <- create(newTemplate(Title("Exchange"), main)).flip
        stranger <- services.templates.use(other, exchange.id, nothingElse, date(1, 1)).flip
        deleted  <- services.templates.delete(other, exchange.id).flip
        many     <- ZIO.foreach((2 to TransactionTemplate.MaxPerOwner).toList)(n =>
                  create(newTemplate(Title.assume(s"T$n"), main))
                )
        tooMany <- create(newTemplate(Title("Too many"), main)).either
      } yield assertTrue(
        foreign == BudgetError.BudgetAccountNotFound(theirs.id),
        payee == BudgetError.PayeeNotFound(theirPayee.id),
        zero == BudgetError.Invalid("amount must be positive"),
        noWhere == BudgetError.Invalid("a transfer needs toBudgetAccountId"),
        unknownRate == BudgetError.Invalid("a transfer between currencies needs toAmountMinor"),
        exchanged.toAmountMinor.contains(400L),
        again == BudgetError.Invalid("a template named Exchange exists, or there are 200 already"),
        stranger == BudgetError.TransactionTemplateNotFound(exchange.id),
        deleted == BudgetError.TransactionTemplateNotFound(exchange.id),
        many.size == TransactionTemplate.MaxPerOwner - 1,
        tooMany.isLeft
      )
    },
    test("templates follow when what they refer to is merged") {
      val testUser = newUser
      for {
        services <- module
        into     <- account(testUser, Title("Main"))
        goes     <- account(testUser, Title("Main again"))
        food     <- category(testUser, Title("Eating"))
        out      <- category(testUser, Title("Eating out"))
        cafe     <- services.money.createPayee(testUser, CreatePayeeRequest(Title("Cafe"), None, None))
        coffee   <-
          services.money.createPayee(testUser, CreatePayeeRequest(Title("Coffee"), None, None))
        trip   <- services.money.createTag(testUser, Title("trip"))
        travel <- services.money.createTag(testUser, Title("travel"))
        _      <- services.templates.create(
               testUser,
               newTemplate(Title("Morning"), goes).copy(
                 categoryId = Some(out.id),
                 payeeId = Some(coffee.id),
                 tags = Some(List(travel.id, trip.id))
               )
             )
        // From an account to itself afterwards
        _ <- services.templates.create(
               testUser,
               newTemplate(Title("Between"), goes)
                 .copy(kind = TransactionKind.Transfer, toBudgetAccountId = Some(into.id))
             )
        _    <- services.merges.mergeBudgetAccounts(testUser, goes.id, into.id, false)
        _    <- services.merges.mergeCategories(testUser, out.id, food.id)
        _    <- services.merges.mergePayees(testUser, coffee.id, cafe.id)
        _    <- services.merges.mergeTags(testUser, travel.id, trip.id)
        left <- services.templates.list(testUser)
      } yield assertTrue(
        left.map(t => (t.name: String, t.budgetAccountId, t.categoryId, t.payeeId, t.tags)) ==
          List(("Morning", into.id, Some(food.id), Some(cafe.id), List(trip.id)))
      )
    },
    test("a pivot table by category and month: refunds, splits, and months with nothing") {
      val testUser = newUser
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        food     <- category(testUser, Title("Eating"))
        out      <- category(testUser, Title("Restaurant"), Some(food))
        home     <- category(testUser, Title("Home"))
        add       = services.money.addTransaction(testUser, _)
        meal     <- add(spent(main, 1_000, date(1, 5)).copy(categoryId = Some(out.id)))
        _        <- add(
               spent(main, 300, date(3, 5)).copy(
                 kind = TransactionKind.Income,
                 refundOf = Some(meal.id)
               )
             )
        _ <- add(
               spent(main, 500, date(3, 6)).copy(splits =
                 Some(List(Split(food.id, 200, None), Split(home.id, 300, None)))
               )
             )
        _        <- add(spent(main, 50, date(1, 7)))
        _        <- add(spent(main, 9_999, date(1, 8)).copy(excludeFromStats = Some(true)))
        _        <- add(spent(main, 9_999, date(4, 1)))
        table    <- pivot(testUser, PivotDimension.Category, PivotDimension.Month)
        parents  <- pivot(testUser, PivotDimension.ParentCategory, PivotDimension.Month)
        turned   <- pivot(testUser, PivotDimension.Month, PivotDimension.Category)
        same     <- pivot(testUser, PivotDimension.Month, PivotDimension.Month).flip
        overview <- services.insights.summary(testUser, quarter, usd, None)
      } yield assertTrue(
        columns(table) == List(("2026-01", 1_050L), ("2026-02", 0L), ("2026-03", 200L)),
        shown(table) == List(
          ("Restaurant", 700L, List(1_000L, 0L, -300L)),
          ("Home", 300L, List(0L, 0L, 300L)),
          ("Eating", 200L, List(0L, 0L, 200L)),
          ("Uncategorized", 50L, List(50L, 0L, 0L))
        ),
        shown(parents).take(1) == List(("Eating", 900L, List(1_000L, 0L, -100L))),
        turned.lines.map(_.name) == List("2026-01", "2026-02", "2026-03"),
        turned.lines.map(_.totalMinor) == table.columns.map(_.totalMinor),
        // As the other reports say
        table.totalMinor == 1_250L,
        overview.expenseMinor == 1_250L,
        same == BudgetError.Invalid("the lines and the columns must be different")
      )
    },
    test("a pivot table by tag and payee: two tags, and still once in the total") {
      val testUser = newUser
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        cafe     <- services.money.createPayee(testUser, CreatePayeeRequest(Title("Cafe"), None, None))
        trip     <- services.money.createTag(testUser, Title("trip"))
        work     <- services.money.createTag(testUser, Title("work"))
        add       = services.money.addTransaction(testUser, _)
        _        <- add(
               spent(main, 100, date(1, 5))
                 .copy(payeeId = Some(cafe.id), tags = Some(List(trip.id, work.id)))
             )
        _     <- add(spent(main, 30, date(1, 6)).copy(tags = Some(List(trip.id))))
        _     <- add(spent(main, 7, date(1, 6)).copy(payeeId = Some(cafe.id)))
        table <- pivot(testUser, PivotDimension.Tag, PivotDimension.Payee)
      } yield assertTrue(
        columns(table) == List(("Cafe", 107L), ("No payee", 30L)),
        shown(table) == List(
          ("trip", 130L, List(100L, 30L)),
          ("work", 100L, List(100L, 0L)),
          ("Untagged", 7L, List(7L, 0L))
        ),
        table.totalMinor == 137L
      )
    },
    test("a pivot table by account: converted, limited to some, and only what the user sees") {
      val (testUser, other) = (newUser, newUser)
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        euros    <- account(testUser, Title("Euros"), eur)
        hidden   <- account(other, Title("Hidden"))
        shared   <- account(other, Title("Shared"))
        _        <- services.money.shareBudgetAccount(other, shared.id, testUser)
        _        <- services.money.acceptInvitation(testUser, shared.id)
        _        <- services.money.addTransaction(testUser, spent(main, 100, date(1, 5)))
        _        <- services.money.addTransaction(testUser, spent(euros, 100, date(1, 5)))
        _        <- services.money.addTransaction(other, spent(hidden, 5_000, date(1, 5)))
        _        <- services.money.addTransaction(other, spent(shared, 40, date(1, 5)))
        noRate   <- pivot(testUser, PivotDimension.BudgetAccount, PivotDimension.Month).flip
        _        <- services.money.addRates(List(FxQuote(eur, usd, date(1, 1), BigDecimal(2))))
        table    <- pivot(testUser, PivotDimension.BudgetAccount, PivotDimension.Payee)
        some     <-
          pivot(
            testUser,
            PivotDimension.BudgetAccount,
            PivotDimension.Payee,
            Some(List(main.id, hidden.id))
          )
      } yield assertTrue(
        noRate == BudgetError.MissingFxRate(eur, usd),
        shown(table).map((name, total, _) => (name, total)) ==
          List(("Euros", 200L), ("Main", 100L), ("Shared", 40L)),
        some.lines.map(_.name) == List("Main")
      )
    },
    test("a pivot table that would be too large is refused") {
      val testUser = newUser
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        tags     <-
          ZIO.foreach((1 to 50).toList)(n =>
            services.money.createTag(testUser, Title.assume(s"t$n"))
          )
        _ <- services.money
               .addTransaction(
                 testUser,
                 spent(main, 100, date(1, 5)).copy(tags = Some(tags.map(_.id)))
               )
        // 50 lines and 1200 months
        refused <- pivot(
                     testUser,
                     PivotDimension.Tag,
                     PivotDimension.Month,
                     period = Period(LocalDate.of(1926, 2, 1), date(1, 31))
                   ).flip
      } yield assertTrue(refused == Pivots.tooLarge)
    },
    test("an OFX statement adds only what is new, and keeps equal purchases apart") {
      val testUser       = newUser
      def entry(id: Int) =
        s"<STMTTRN><DTPOSTED>20260105<TRNAMT>-3.00<FITID>$id<NAME>Coffee</STMTTRN>"
      def statement(id: Int*) =
        s"<OFX><STMTRS><CURDEF>USD\n${id.map(entry).mkString}</STMTRS></OFX>"
      for {
        services <- module
        main     <- account(testUser, Title("Main"))
        euros    <- account(testUser, Title("Euros"), eur)
        load      = (budgetAccount: BudgetAccount, text: String) =>
                 services.money
                   .importStatement(testUser, budgetAccount.id, text, false, StatementFormat.Ofx)
        first   <- load(main, statement(1, 2))
        next    <- load(main, statement(2, 3))
        refused <- load(euros, statement(4)).flip
      } yield assertTrue(
        first.imported == 2,
        (next.imported, next.duplicates) == (1, 1),
        refused ==
          BudgetError.ImportFailed(List("the statement isn't in the account's currency, EUR"))
      )
    }
  ).provide(TestServices.budget)

}
