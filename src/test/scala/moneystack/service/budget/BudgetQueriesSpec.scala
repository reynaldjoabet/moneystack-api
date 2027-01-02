package moneystack.service.budget

import java.time.{Instant, LocalDate, YearMonth}
import java.util.UUID

import scala.util.Random as Draw

import zio.{Tag as _, *}
import zio.test.*

import moneystack.model.{FreeText, Period, Title}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.repository.budget.*
import moneystack.repository.UserDatabase
import moneystack.testkit.JavaTimeEquality
import resourceserver.infra.PostgresDatabase
import resourceserver.model.database.PoolSize
import resourceserver.model.jose.Subject
import resourceserver.testkit.TestDatabase

/**
  * The list and the reports, which the database calculates, against `InMemoryReports`: hundreds of
  * drawn transactions of a user who shares some accounts, in three currencies, with splits,
  * refunds, transfers and all that is left out of reports. The same ones in every run.
  */
object BudgetQueriesSpec extends ZIOSpecDefault with JavaTimeEquality {

  private val usd    = CurrencyCode.USD
  private val eur    = CurrencyCode.EUR
  private val gbp    = CurrencyCode.GBP
  private val eve    = Subject.assume("eve")
  private val anna   = Subject.assume("anna")
  private val today  = LocalDate.of(2026, 6, 17)
  private val year   = Period(LocalDate.of(2026, 1, 1), LocalDate.of(2026, 12, 31))
  private val spring = Period(LocalDate.of(2026, 2, 10), LocalDate.of(2026, 5, 20))

  private final case class World(
      transactionRepository: TransactionRepository,
      money: MoneyService,
      plans: BudgetPlanService,
      insights: InsightService,
      budgetAccounts: List[BudgetAccount],
      visible: Map[Subject, List[BudgetAccount]],
      categories: List[Category],
      tags: List[Tag],
      budgets: List[Budget],
      objectives: List[Objective],
      transactions: List[Transaction],
      fx: FxTable
  ) {

    def ids(user: Subject): Set[BudgetAccountId] = visible(user).map(_.id).toSet

    def seen(user: Subject): List[Transaction] = {
      val ownBudgetAccountIds = ids(user)
      transactions
        .filter(t =>
          ownBudgetAccountIds(t.budgetAccountId) || t.toBudgetAccountId.exists(ownBudgetAccountIds)
        )
        .map(_.seenBy(user, ownBudgetAccountIds))
    }

    def byId(user: Subject): Map[BudgetAccountId, BudgetAccount] =
      visible(user).map(a => a.id -> a).toMap

    def entries(user: Subject, currency: CurrencyCode): List[(TransactionId, Entry)] =
      InMemoryReports
        .entries(seen(user), byId(user), fx, currency)
        .fold(e => throw new AssertionError(e.toString), identity)

  }

  private val world: RIO[Scope, World] = {
    val draw                                                = new Draw(20261228L)
    def id()                                                = new UUID(draw.nextLong(), draw.nextLong())
    def one[A](from: List[A]): A                            = from(draw.nextInt(from.size))
    def some[A](share: Double)(a: => A)                     = Option.when(draw.nextDouble() < share)(a)
    def day()                                               = year.from.plusDays(draw.nextInt(365).toLong)
    def few[A](from: List[A]): List[A]                      = from.filter(_ => draw.nextInt(5) == 0)
    def budgetAccount(name: String, currency: CurrencyCode) =
      BudgetAccount(
        BudgetAccountId.assume(id()),
        eve,
        Title.assume(name),
        BudgetAccountKind.Checking,
        currency,
        5_000L,
        false,
        Instant.EPOCH
      )

    val budgetAccounts =
      List(
        budgetAccount("Main", usd),
        budgetAccount("Joint", eur),
        budgetAccount("Trip", gbp),
        budgetAccount("Hidden", usd)
      )
    val sharedBudgetAccounts = List(budgetAccounts(1), budgetAccounts(2))
    val top                  = List("Food", "Rent", "Fun").map(n => Fixtures.category(n).copy(ownerId = eve))
    val salary               = Fixtures.category("Pay", CategoryKind.Income).copy(ownerId = eve)
    val categories           = salary :: top ++ top.map(c =>
      Fixtures.category(s"${c.name} out", parentCategory = Some(c)).copy(ownerId = eve)
    )
    val tags    = List("a", "b", "c").map(n => Tag(TagId.assume(id()), eve, Title.assume(n), None))
    val budgets = List(
      Fixtures
        .budget(Recurrence.Monthly, LocalDate.of(2025, 12, 5))
        .copy(categoryIds = List(top(0).id), rollover = true),
      Fixtures
        .budget(Recurrence.Weekly, LocalDate.of(2026, 1, 1))
        .copy(budgetAccountIds = List(budgetAccounts(1).id), currency = eur),
      Fixtures
        .budget(Recurrence.Monthly, LocalDate.of(2026, 3, 1))
        .copy(excludedCategoryIds = List(top(1).id))
    ).map(_.copy(ownerId = eve))
    val objectives = List(usd, eur).map(currency =>
      Objective(
        ObjectiveId.assume(id()),
        eve,
        ObjectiveKind.Goal,
        Title("Goal"),
        1_000_000L,
        currency,
        None,
        None,
        false,
        Instant.EPOCH
      )
    )
    val words    = List("Café", "ÄPFEL", "100% off", "under_score", "Σίσυφος", "plain", "12.50")
    val fxQuotes = (1 to 60).toList.flatMap(n =>
      List(
        FxQuote(eur, usd, year.from.plusDays(n * 5L), BigDecimal(100 + draw.nextInt(20)) / 100),
        FxQuote(
          usd,
          gbp,
          year.from.plusDays(n * 6L),
          BigDecimal(7000 + draw.nextInt(1500)) / 10000
        ),
        FxQuote(eur, gbp, year.from.plusDays(n * 7L), BigDecimal(8000 + draw.nextInt(900)) / 10000)
      )
    )

    def transaction(n: Int, earlierTransactions: List[Transaction]): Transaction = {
      val fromBudgetAccount = one(budgetAccounts)
      val transactionKind   = one(
        List(
          TransactionKind.Expense,
          TransactionKind.Expense,
          TransactionKind.Expense,
          TransactionKind.Income,
          TransactionKind.Income,
          TransactionKind.Transfer
        )
      )
      val amount             = 3L + draw.nextInt(20_000)
      val boughtTransactions = earlierTransactions.filter(_.kind == TransactionKind.Expense)
      def purchaseId         =
        Option.when(transactionKind == TransactionKind.Income && boughtTransactions.nonEmpty)(
          one(boughtTransactions).id
        )
      val refund = some(0.4)(purchaseId).flatten
      val splits =
        if (transactionKind == TransactionKind.Transfer || refund.isDefined) Nil
        else
          some(0.3)(
            List(1L, amount - 1).map(a =>
              Split(one(categories).id, a, None, few(tags).map(_.id), some(0.3)(purchaseId).flatten)
            )
          ).getOrElse(Nil)
      Fixtures
        .transaction(
          fromBudgetAccount,
          transactionKind,
          amount,
          day(),
          title = s"${one(words)} $n",
          splits = splits
        )
        .copy(
          ownerId = eve,
          createdBy = eve,
          id = TransactionId.assume(id()),
          note = some(0.3)(FreeText.assume(s"Note ${one(words)}")),
          categoryId =
            if (transactionKind == TransactionKind.Transfer || splits.nonEmpty) None
            else some(0.8)(one(categories).id),
          tags = few(tags).map(_.id),
          toBudgetAccountId = Option.when(transactionKind == TransactionKind.Transfer)(
            one(budgetAccounts.filter(_.id != fromBudgetAccount.id)).id
          ),
          toAmountMinor = Option.when(transactionKind == TransactionKind.Transfer)(amount + 1),
          refundOf = refund,
          objectiveId = some(0.2)(one(objectives).id),
          excludedBudgets = few(budgets).map(_.id),
          excludeFromStats = draw.nextInt(10) == 0,
          createdAt = Instant.EPOCH.plusSeconds(n.toLong)
        )
    }
    val transactions =
      (1 to 500)
        .foldLeft(List.empty[Transaction])((made, n) => transaction(n, made) :: made)
        .reverse

    for {
      made     <- TestDatabase.scoped()
      database <- PostgresDatabase
                    .scoped(made.config.copy(poolSize = PoolSize(4)))
                    .flatMap(UserDatabase.make)
      budgetAccountRepository = BudgetAccountRepository(database)
      catalog                 = CatalogRepository(database)
      transactionRepository   = TransactionRepository(database)
      planRepository          = BudgetPlanRepository(database)
      loader                  = BudgetDataLoader(
                 budgetAccountRepository,
                 catalog,
                 transactionRepository,
                 EntryRepository(database)
               )
      moneyService = MoneyService(
                       budgetAccountRepository,
                       catalog,
                       transactionRepository,
                       planRepository,
                       ImportRepository(database)
                     )
      _ <- ZIO.foreachDiscard(budgetAccounts)(budgetAccountRepository.create)
      _ <- ZIO.foreachDiscard(categories)(catalog.createCategory)
      _ <- ZIO.foreachDiscard(tags)(catalog.createTag)
      _ <- ZIO.foreachDiscard(budgets)(planRepository.createBudget)
      _ <- ZIO.foreachDiscard(objectives)(planRepository.createObjective)
      _ <- catalog.upsertRates(fxQuotes)
      _ <- ZIO.foreachDiscard(transactions)(transactionRepository.insert)
      _ <-
        ZIO.foreachDiscard(sharedBudgetAccounts)(a =>
          (moneyService.shareBudgetAccount(eve, a.id, anna) *> moneyService
            .acceptInvitation(anna, a.id))
            .mapError(e => new AssertionError(e.toString))
        )
    } yield World(
      transactionRepository,
      moneyService,
      BudgetPlanService(database, loader, budgetAccountRepository, catalog, planRepository),
      InsightService(loader),
      budgetAccounts,
      Map(eve -> budgetAccounts, anna -> sharedBudgetAccounts),
      categories,
      tags,
      budgets,
      objectives,
      transactions,
      FxTable(fxQuotes)
    )
  }

  private def filters(world: World): List[TransactionFilter] = {
    val allFilter = TransactionFilter(None, None, None, year.from, year.to, 1000)
    val single    = List(
      allFilter,
      allFilter.copy(from = spring.from, to = spring.to),
      allFilter.copy(limit = 7)
    ) ++
      world.budgetAccounts.map(x => allFilter.copy(budgetAccount = Some(x.id))) ++
      world.categories.map(c => allFilter.copy(category = Some(c.id))) ++
      world.tags.map(t => allFilter.copy(tags = List(t.id))) ++
      world.tags.map(t => allFilter.copy(excludedTags = List(t.id))) ++
      List(
        "café",
        "äpfel",
        "%",
        "_",
        "ΣΊΣΥΦΟΣ",
        "NOTE",
        "note pl",
        " plain ",
        "",
        "12.5",
        "\\",
        "'",
        "nothing"
      )
        .map(q => allFilter.copy(search = Some(q))) ++
      world.transactions
        .take(20)
        .map(t => allFilter.copy(search = Some((BigDecimal(t.amountMinor) / 100).toString)))
    val amounts = for {
      currency    <- List(None, Some(usd), Some(eur), Some(gbp))
      (a, budget) <- List(
                       (Some(5_000L), None),
                       (None, Some(5_000L)),
                       (Some(4_000L), Some(9_000L)),
                       (Some(-1L), Some(Long.MaxValue)),
                       (Some(0L), Some(0L)),
                       (Some(9L), Some(3L))
                     )
    } yield allFilter.copy(minAmountMinor = a, maxAmountMinor = budget, currency = currency)
    // Exactly an amount of one of them after converting it, where rounding decides
    val edges =
      world.transactions.filter(_.budgetAccountId == world.budgetAccounts(1).id).take(40).flatMap {
        transaction =>
          Reports
            .convert(world.fx, transaction.amountMinor, eur, usd, transaction.date)
            .toOption
            .map(a =>
              allFilter
                .copy(minAmountMinor = Some(a), maxAmountMinor = Some(a), currency = Some(usd))
            )
      }
    val mixed = for {
      tag      <- world.tags
      category <- world.categories
    } yield allFilter.copy(
      tags = List(tag.id),
      excludedTags = world.tags.take(1).filter(_.id != tag.id).map(_.id),
      category = Some(category.id),
      minAmountMinor = Some(1_000L),
      currency = Some(eur)
    )
    single ++ amounts ++ edges ++ mixed
  }

  private def sortedTotals(categoryTotals: List[CategoryTotal]): List[CategoryTotal] =
    categoryTotals
      .map(c => c.copy(subcategories = sortedTotals(c.subcategories)))
      .sortBy(c => (-c.amountMinor, c.categoryId.fold("")(_.value.toString)))

  def spec = suite("the queries of the budget")(
    test("the list finds what the filter lets through, for the owner and for a member") {
      for {
        world <- world
        wrong <-
          ZIO.filter(List(eve, anna).flatMap(user => filters(world).map(user -> _))) {
            (user, transactionFilter) =>
              world.money
                .transactions(user, transactionFilter)
                .either
                .map { found =>
                  val visible = world
                    .seen(user)
                    .filter(transaction =>
                      !transaction.date.isBefore(transactionFilter.from) && !transaction.date
                        .isAfter(transactionFilter.to) && transactionFilter.budgetAccount.forall(
                        budgetAccountId =>
                          world.ids(user)(
                            budgetAccountId
                          ) && (transaction.budgetAccountId == budgetAccountId || transaction.toBudgetAccountId
                            .contains(budgetAccountId))
                      )
                    )
                  found != InMemoryReports
                    .select(transactionFilter, visible, world.byId(user), world.fx)
                }
          }
        secret <- world.money.transactions(
                    anna,
                    TransactionFilter(None, None, Some("note"), year.from, year.to, 1000)
                  )
      } yield assertTrue(
        wrong.isEmpty,
        secret.nonEmpty,
        secret.forall(t => world.ids(anna)(t.budgetAccountId))
      )
    },
    test("the insights are those of the single transactions") {
      for {
        world  <- world
        checks <- ZIO.foreach(
                    for {
                      user     <- List(eve, anna)
                      currency <- List(usd, eur, gbp)
                      period   <- List(year, spring)
                    } yield (user, currency, period)
                  ) { (user, currency, period) =>
                    val some               = Some(world.visible(user).take(1).map(_.id))
                    val pairs              = world.entries(user, currency)
                    val entries            = pairs.map((_, entry) => entry)
                    def in(period: Period) = pairs.filter((_, e) => period.contains(e.date))
                    val month              = YearMonth.of(2026, 4)
                    val april              = Period(month.atDay(1), month.atEndOfMonth)
                    val largest            = in(april)
                      .filter((_, entry) => entry.kind == CategoryKind.Expense)
                      .groupMapReduce((transactionId, _) => transactionId)((_, entry) =>
                        entry.amountMinor
                      )(_ + _)
                      .maxByOption((_, amountMinor) => amountMinor)
                      .map((transactionId, _) => transactionId)
                    val only = InMemoryReports
                      .entries(
                        world.seen(user).filter(t => some.exists(_.contains(t.budgetAccountId))),
                        world.byId(user),
                        world.fx,
                        currency
                      )
                      .getOrElse(Nil)
                      .filter((_, e) => period.contains(e.date))
                    val movedEntries = InMemoryReports
                      .transferEntries(world.seen(user), world.byId(user), world.fx, currency)
                      .getOrElse(Nil)
                      .map((_, entry) => entry)
                    val dates = (1 to 12).toList.map(YearMonth.of(2026, _).atEndOfMonth)
                    for {
                      summary                <- world.insights.summary(user, period, currency, None)
                      partly                 <- world.insights.summary(user, period, currency, some)
                      spendingCategoryTotals <-
                        world.insights
                          .categories(user, period, CategoryKind.Expense, currency, None)
                      earning <-
                        world.insights.categories(user, period, CategoryKind.Income, currency, None)
                      trends <- ZIO.foreach(Bucket.values.toList)(b =>
                                  world.insights.trend(user, period, b, currency, None).map(b -> _)
                                )
                      compared  <- world.insights.compare(user, period, currency)
                      flowLinks <- world.insights.cashflow(user, period, currency)
                      tagTotals <-
                        world.insights.tags(user, period, Nil, currency, transfers = true)
                      recap   <- world.insights.recap(user, month, currency)
                      history <- world.insights.balanceHistory(user, year, currency)
                    } yield List(
                      "summary" -> (summary == Reports
                        .summary(
                          entries,
                          period,
                          currency,
                          in(period).map((transactionId, _) => transactionId).distinct.size
                        )),
                      "summary of an account" -> (partly == Reports
                        .summary(
                          only.map((_, entry) => entry),
                          period,
                          currency,
                          only.map((transactionId, _) => transactionId).distinct.size
                        )),
                      "spending" -> (sortedTotals(spendingCategoryTotals) == sortedTotals(
                        Reports.byCategory(entries, period, CategoryKind.Expense, world.categories)
                      )),
                      "earning" -> (sortedTotals(earning) == sortedTotals(
                        Reports.byCategory(entries, period, CategoryKind.Income, world.categories)
                      )),
                      "trend" -> trends.forall((b, trendPoints) =>
                        trendPoints == Reports.trend(entries, period, b)
                      ),
                      "compare" -> (compared.toSet == Reports
                        .compare(entries, period, world.categories)
                        .toSet),
                      "cashflow" -> (flowLinks.toSet == Reports
                        .cashflow(entries, period, world.categories)
                        .toSet),
                      "tags" -> (tagTotals.toSet == Reports
                        .byTag(
                          entries ++ movedEntries,
                          period,
                          if (user == eve) world.tags else Nil
                        )
                        .toSet),
                      "recap" -> (recap.copy(topCategories = Nil) == Reports
                        .recap(
                          entries,
                          month,
                          world.categories,
                          currency,
                          in(april).map((transactionId, _) => transactionId).distinct.size,
                          largest
                        )
                        .copy(topCategories = Nil)),
                      "history" -> (history == dates.map(d =>
                        d -> Reports
                          .balances(world.visible(user), world.seen(user), d, world.fx, currency)
                          .fold(_ => 0L, _.map(_.baseMinor).sum)
                      ))
                    ).collect { case (name, false) => s"$name $user $currency $period" }
                  }
      } yield assertTrue(checks.flatten.isEmpty)
    },
    test("a pivot table of any two dimensions has the sums of the single transactions") {
      val parents                                                                    = (world: World) => world.categories.map(c => c.id -> c.parentId).toMap
      def keysOf(world: World, entry: Entry): PivotDimension => List[Option[String]] = {
        case PivotDimension.Category       => List(entry.categoryId.map(_.value.toString))
        case PivotDimension.ParentCategory =>
          List(
            entry.categoryId.map(id => parents(world).get(id).flatten.getOrElse(id).value.toString)
          )
        case PivotDimension.Payee => List(None)
        case PivotDimension.Tag   =>
          if (entry.tags.isEmpty) List(None)
          else entry.tags.distinct.map(tagId => Some(tagId.value.toString))
        case PivotDimension.BudgetAccount => List(Some(entry.budgetAccountId.value.toString))
        case PivotDimension.Month         => List(Some(YearMonth.from(entry.date).toString))
      }
      def sums[Key](keyed: List[(Key, Long)]): Map[Key, Long] =
        keyed
          .groupMapReduce((key, _) => key)((_, amount) => amount)(_ + _)
          .filter((_, sum) => sum != 0L)
      val dimensions = PivotDimension.values.toList
      for {
        world <- world
        wrong <-
          ZIO.filter(
            for {
              user         <- List(eve, anna)
              currency     <- List(usd, eur)
              categoryKind <- CategoryKind.values.toList
              line         <- dimensions
              column       <- dimensions
              if line != column
            } yield (user, currency, categoryKind, line, column)
          ) { (user, currency, categoryKind, line, column) =>
            val entries = world
              .entries(user, currency)
              .map((_, entry) => entry)
              .filter(entry => entry.kind == categoryKind && spring.contains(entry.date))
            val ofLines   = sums(entries.flatMap(e => keysOf(world, e)(line).map(_ -> e.amountMinor)))
            val ofColumns =
              sums(entries.flatMap(e => keysOf(world, e)(column).map(_ -> e.amountMinor)))
            val inside = sums(
              for {
                entry     <- entries
                lineKey   <- keysOf(world, entry)(line)
                columnKey <- keysOf(world, entry)(column)
              } yield (lineKey, columnKey) -> entry.amountMinor
            )
            world.insights
              .pivot(user, line, column, spring, categoryKind, currency, None)
              .map { pivotTable =>
                val cells = for {
                  pivotLine             <- pivotTable.lines
                  (pivotColumn, amount) <- pivotTable.columns.zip(pivotLine.amountsMinor)
                } yield (pivotLine.key, pivotColumn.key) -> amount
                sums(pivotTable.lines.map(l => l.key -> l.totalMinor)) != ofLines ||
                sums(pivotTable.columns.map(c => c.key -> c.totalMinor)) != ofColumns ||
                sums(cells) != inside ||
                pivotTable.totalMinor != entries.map(_.amountMinor).sum
              }
          }
      } yield assertTrue(wrong.isEmpty)
    },
    test("transfers are suggested among all that can be one, with the whole transactions") {
      for {
        world      <- world
        found      <- world.money.transferSuggestions(eve, year, 0, 1000)
        firstOnes  <- world.money.transferSuggestions(eve, year, 0, 2)
        ofMember   <- world.money.transferSuggestions(anna, year, 0, 1000)
        candidates <-
          world.transactionRepository.transferCandidates(eve, world.budgetAccounts.map(_.id), year)
        byId               = world.transactions.map(t => t.id -> t).toMap
        expectedCandidates = InMemoryReports.transferCandidates(eve, world.transactions)
        expected           = Transfers
                     .suggest(
                       expectedCandidates,
                       world.byId(eve),
                       world.fx,
                       Set.empty,
                       0
                     )
                     .map(s => TransferMatch(byId(s.expense.id), byId(s.income.id), s.score))
      } yield assertTrue(
        candidates.sizeIs > 100,
        candidates == expectedCandidates,
        expected.sizeIs >= 3,
        found == expected,
        firstOnes == expected.take(2),
        ofMember.isEmpty
      )
    },
    test("budgets, objectives and the calendar are those of the single transactions") {
      for {
        world     <- world
        views     <- world.plans.budgets(eve, today)
        histories <-
          ZIO.foreach(world.budgets)(b =>
            world.plans.budgetHistory(eve, b.id, today, 60).map(b -> _)
          )
        averages <-
          ZIO.foreach(world.budgets)(b =>
            world.plans.budgetAverages(eve, b.id, today, 3).map(b -> _)
          )
        counted <-
          ZIO.foreach(world.budgets)(b =>
            world.plans.budgetTransactions(eve, b.id, today).map(b -> _)
          )
        noCategoryTotals    <- world.plans.unbudgeted(eve, year, gbp)
        behind              <- world.plans.unbudgetedTransactions(eve, year, gbp)
        objectiveProgresses <- world.plans.objectives(eve)
        calendar            <- world.plans.calendar(eve, spring, today, usd)
        entries              = List(usd, eur, gbp).map(c => c -> world.entries(eve, c)).toMap
        entriesOf            = (budget: Budget) => entries(budget.currency).map((_, entry) => entry)
        inPounds             = entries(gbp).map((_, entry) => entry)
        openEntries          =
          Reports.unbudgetedEntries(world.budgets, inPounds, year, world.categories).toSet
        moves =
          world.transactions.flatMap(t =>
            Reports.effects(t).map((id, delta) => (id, t.date, delta))
          )
        expected = Calendars.build(
                     world.budgetAccounts,
                     moves.filter((_, date, _) => !date.isAfter(spring.to)),
                     Nil,
                     entries(usd).map((_, entry) => entry),
                     entries(usd)
                       .distinctBy((transactionId, _) => transactionId)
                       .groupMapReduce((_, entry) => entry.date)(_ => 1)(_ + _),
                     spring,
                     today,
                     world.fx,
                     usd
                   )
      } yield assertTrue(
        views.size == 3,
        views.forall(v =>
          v.status == Reports.status(v.budget, entriesOf(v.budget), world.categories, today)
        ),
        histories.forall((b, h) =>
          h.map(x => (x.period, x.spentMinor)) == Reports
            .history(b, entriesOf(b), world.categories, today, 60)
        ),
        averages.forall((b, a) =>
          a == Reports.averages(b, entriesOf(b), world.categories, today, 3)
        )
      ) && assertTrue(
        counted.forall { (budget, foundPeriodTransactions) =>
          val countedEntries = Reports
            .counted(budget, entriesOf(budget), foundPeriodTransactions.period, world.categories)
            .toSet
          foundPeriodTransactions.transactions.map(_.id).toSet ==
            entries(budget.currency).collect { case (id, e) if countedEntries(e) => id }.toSet
        },
        sortedTotals(noCategoryTotals) == sortedTotals(
          Reports.unbudgeted(world.budgets, inPounds, year, world.categories)
        ),
        behind.transactions.map(_.id).toSet ==
          entries(gbp).collect { case (id, e) if openEntries(e) => id }.toSet,
        behind.transactions.nonEmpty
      ) && assertTrue(
        objectiveProgresses.size == 2,
        objectiveProgresses.forall { objectiveProgress =>
          val objective = objectiveProgress.objective
          val linked    = world.transactions.filter(_.objectiveId.contains(objective.id))
          val sums      = linked.flatMap(transaction =>
            Reports
              .convert(
                world.fx,
                transaction.amountMinor,
                world.byId(eve)(transaction.budgetAccountId).currency,
                objective.currency,
                transaction.date
              )
              .toOption
              .map(transaction.kind -> _)
          )
          linked.nonEmpty && objectiveProgress == Reports.objective(objective, sums, linked.size)
        },
        Right(calendar) == expected
      )
    },
    test("a missing rate is an error only when a transaction needs it") {
      val chf               = CurrencyCode("CHF")
      val transactionFilter = TransactionFilter(
        None,
        None,
        None,
        year.from,
        year.to,
        10,
        minAmountMinor = Some(1L),
        currency = Some(chf)
      )
      for {
        world  <- world
        needed <- world.money.transactions(eve, transactionFilter).either
        other  <-
          world.money.transactions(eve, transactionFilter.copy(search = Some("nothing"))).either
        report <- world.insights.summary(eve, year, chf, None).either
      } yield assertTrue(
        needed.left.exists { case BudgetError.MissingFxRate(_, to) => to == chf; case _ => false },
        other == Right(Nil),
        report.left.exists { case BudgetError.MissingFxRate(_, to) => to == chf; case _ => false }
      )
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(2.minutes)

}
