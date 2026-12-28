package moneystack.service.budget

import java.time.{Instant, LocalDate, YearMonth}
import java.util.UUID

import scala.util.Random as Draw

import zio.{Tag as _, *}
import zio.test.*

import moneystack.model.budget.*
import moneystack.model.budget.MoneyApi.Filter
import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.model.text.{FreeText, Title}
import moneystack.repository.budget.*
import resourceserver.infra.CommonDatabase
import resourceserver.model.database.PoolSize
import resourceserver.model.jose.Subject
import resourceserver.testkit.TestDatabase

/**
  * The list and the reports, which the database calculates, against `InMemoryReports`: hundreds of
  * drawn transactions of a user who shares some wallets, in three currencies, with splits, refunds,
  * transfers and all that is left out of reports. The same ones in every run.
  */
object BudgetQueriesSpec extends ZIOSpecDefault {

  // Whole reports are compared, of many types
  given CanEqual[Any, Any] = CanEqual.derived

  private val usd    = CurrencyCode.USD
  private val eur    = CurrencyCode.EUR
  private val gbp    = CurrencyCode.GBP
  private val eve    = Subject.assume("eve")
  private val anna   = Subject.assume("anna")
  private val today  = LocalDate.of(2026, 6, 17)
  private val year   = Period(LocalDate.of(2026, 1, 1), LocalDate.of(2026, 12, 31))
  private val spring = Period(LocalDate.of(2026, 2, 10), LocalDate.of(2026, 5, 20))

  private final case class World(
      money: MoneyService,
      plans: PlanService,
      insights: InsightService,
      wallets: List[Wallet],
      visible: Map[Subject, List[Wallet]],
      categories: List[Category],
      tags: List[Tag],
      budgets: List[Budget],
      objectives: List[Objective],
      transactions: List[Transaction],
      fx: FxTable
  ) {

    def ids(user: Subject): Set[WalletId] = visible(user).map(_.id).toSet

    def seen(user: Subject): List[Transaction] = {
      val mine = ids(user)
      transactions
        .filter(t => mine(t.walletId) || t.toWalletId.exists(mine))
        .map(_.seenBy(user, mine))
    }

    def byId(user: Subject): Map[WalletId, Wallet] = visible(user).map(w => w.id -> w).toMap

    def entries(user: Subject, currency: CurrencyCode): List[(TransactionId, Entry)] =
      InMemoryReports
        .entries(seen(user), byId(user), fx, currency)
        .fold(e => throw new AssertionError(e.toString), identity)

  }

  private val world: RIO[Scope, World] = {
    val draw                                  = new Draw(20261228L)
    def id()                                  = new UUID(draw.nextLong(), draw.nextLong())
    def one[A](from: List[A]): A              = from(draw.nextInt(from.size))
    def some[A](share: Double)(a: => A)       = Option.when(draw.nextDouble() < share)(a)
    def day()                                 = year.from.plusDays(draw.nextInt(365).toLong)
    def few[A](from: List[A]): List[A]        = from.filter(_ => draw.nextInt(5) == 0)
    def wallet(name: String, c: CurrencyCode) =
      Wallet(
        WalletId.assume(id()),
        eve,
        Title.assume(name),
        WalletKind.Checking,
        c,
        5_000L,
        false,
        Instant.EPOCH
      )

    val wallets =
      List(wallet("Main", usd), wallet("Joint", eur), wallet("Trip", gbp), wallet("Hidden", usd))
    val shared     = List(wallets(1), wallets(2))
    val top        = List("Food", "Rent", "Fun").map(n => Fixtures.category(n).copy(ownerId = eve))
    val salary     = Fixtures.category("Pay", CategoryKind.Income).copy(ownerId = eve)
    val categories = salary :: top ++ top.map(c =>
      Fixtures.category(s"${c.name} out", parent = Some(c)).copy(ownerId = eve)
    )
    val tags    = List("a", "b", "c").map(n => Tag(TagId.assume(id()), eve, Title.assume(n), None))
    val budgets = List(
      Fixtures
        .budget(Recurrence.Monthly, LocalDate.of(2025, 12, 5))
        .copy(categoryIds = List(top(0).id), rollover = true),
      Fixtures
        .budget(Recurrence.Weekly, LocalDate.of(2026, 1, 1))
        .copy(walletIds = List(wallets(1).id), currency = eur),
      Fixtures
        .budget(Recurrence.Monthly, LocalDate.of(2026, 3, 1))
        .copy(excludedCategoryIds = List(top(1).id))
    ).map(_.copy(ownerId = eve))
    val objectives = List(usd, eur).map(c =>
      Objective(
        ObjectiveId.assume(id()),
        eve,
        ObjectiveKind.Goal,
        Title("Goal"),
        1_000_000L,
        c,
        None,
        None,
        false,
        Instant.EPOCH
      )
    )
    val words = List("Café", "ÄPFEL", "100% off", "under_score", "Σίσυφος", "plain", "12.50")
    val rates = (1 to 60).toList.flatMap(n =>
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

    def transaction(n: Int, before: List[Transaction]): Transaction = {
      val from = one(wallets)
      val kind = one(
        List(
          TxKind.Expense,
          TxKind.Expense,
          TxKind.Expense,
          TxKind.Income,
          TxKind.Income,
          TxKind.Transfer
        )
      )
      val amount   = 3L + draw.nextInt(20_000)
      val bought   = before.filter(_.kind == TxKind.Expense)
      def purchase = Option.when(kind == TxKind.Income && bought.nonEmpty)(one(bought).id)
      val refund   = some(0.4)(purchase).flatten
      val splits   =
        if (kind == TxKind.Transfer || refund.isDefined) Nil
        else
          some(0.3)(
            List(1L, amount - 1).map(a =>
              Split(one(categories).id, a, None, few(tags).map(_.id), some(0.3)(purchase).flatten)
            )
          ).getOrElse(Nil)
      Fixtures
        .tx(from, kind, amount, day(), title = s"${one(words)} $n", splits = splits)
        .copy(
          ownerId = eve,
          createdBy = eve,
          id = TransactionId.assume(id()),
          note = some(0.3)(FreeText.assume(s"Note ${one(words)}")),
          categoryId =
            if (kind == TxKind.Transfer || splits.nonEmpty) None else some(0.8)(one(categories).id),
          tags = few(tags).map(_.id),
          toWalletId =
            Option.when(kind == TxKind.Transfer)(one(wallets.filter(_.id != from.id)).id),
          toAmountMinor = Option.when(kind == TxKind.Transfer)(amount + 1),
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
      made            <- TestDatabase.scoped()
      database        <- CommonDatabase.scoped(made.config.copy(poolSize = PoolSize(4)))
      walletRepository = WalletRepository(database)
      catalog          = CatalogRepository(database)
      stored           = TransactionRepository(database)
      planned          = PlanRepository(database)
      loader           = Loader(walletRepository, catalog, stored, EntryRepository(database))
      money            = MoneyService(walletRepository, catalog, stored, planned, ImportRepository(database))
      _               <- ZIO.foreachDiscard(wallets)(walletRepository.create)
      _               <- ZIO.foreachDiscard(categories)(catalog.createCategory)
      _               <- ZIO.foreachDiscard(tags)(catalog.createTag)
      _               <- ZIO.foreachDiscard(budgets)(planned.createBudget)
      _               <- ZIO.foreachDiscard(objectives)(planned.createObjective)
      _               <- catalog.upsertRates(rates)
      _               <- ZIO.foreachDiscard(transactions)(stored.insert)
      _               <- ZIO.foreachDiscard(shared)(w =>
             (money.shareWallet(eve, w.id, anna) *> money.acceptInvitation(anna, w.id))
               .mapError(e => new AssertionError(e.toString))
           )
    } yield World(
      money,
      PlanService(database, loader, walletRepository, catalog, planned),
      InsightService(loader),
      wallets,
      Map(eve -> wallets, anna -> shared),
      categories,
      tags,
      budgets,
      objectives,
      transactions,
      FxTable(rates)
    )
  }

  private def filters(w: World): List[Filter] = {
    val all    = Filter(None, None, None, year.from, year.to, 1000)
    val single = List(all, all.copy(from = spring.from, to = spring.to), all.copy(limit = 7)) ++
      w.wallets.map(x => all.copy(wallet = Some(x.id))) ++
      w.categories.map(c => all.copy(category = Some(c.id))) ++
      w.tags.map(t => all.copy(tags = List(t.id))) ++
      w.tags.map(t => all.copy(excludedTags = List(t.id))) ++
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
        .map(q => all.copy(search = Some(q))) ++
      w.transactions
        .take(20)
        .map(t => all.copy(search = Some((BigDecimal(t.amountMinor) / 100).toString)))
    val amounts = for {
      currency <- List(None, Some(usd), Some(eur), Some(gbp))
      (a, b)   <- List(
                  (Some(5_000L), None),
                  (None, Some(5_000L)),
                  (Some(4_000L), Some(9_000L)),
                  (Some(-1L), Some(Long.MaxValue)),
                  (Some(0L), Some(0L)),
                  (Some(9L), Some(3L))
                )
    } yield all.copy(minAmountMinor = a, maxAmountMinor = b, currency = currency)
    // Exactly an amount of one of them after converting it, where rounding decides
    val edges = w.transactions.filter(_.walletId == w.wallets(1).id).take(40).flatMap { t =>
      Reports
        .convert(w.fx, t.amountMinor, eur, usd, t.date)
        .toOption
        .map(a =>
          all.copy(minAmountMinor = Some(a), maxAmountMinor = Some(a), currency = Some(usd))
        )
    }
    val mixed = for {
      t <- w.tags
      c <- w.categories
    } yield all.copy(
      tags = List(t.id),
      excludedTags = w.tags.take(1).filter(_.id != t.id).map(_.id),
      category = Some(c.id),
      minAmountMinor = Some(1_000L),
      currency = Some(eur)
    )
    single ++ amounts ++ edges ++ mixed
  }

  private def sortedTotals(cs: List[CategoryTotal]): List[CategoryTotal] =
    cs.map(c => c.copy(subcategories = sortedTotals(c.subcategories)))
      .sortBy(c => (-c.amountMinor, c.categoryId.fold("")(_.value.toString)))

  def spec = suite("the queries of the budget")(
    test("the list finds what the filter lets through, for the owner and for a member") {
      for {
        w     <- world
        wrong <- ZIO.filter(List(eve, anna).flatMap(user => filters(w).map(user -> _))) { (user, f) =>
                   w.money
                     .transactions(user, f)
                     .either
                     .map { found =>
                       val visible = w
                         .seen(user)
                         .filter(t =>
                           !t.date.isBefore(f.from) && !t.date.isAfter(f.to) && f.wallet.forall(
                             id =>
                               w.ids(user)(id) && (t.walletId == id || t.toWalletId.contains(id))
                           )
                         )
                       found != InMemoryReports.select(f, visible, w.byId(user), w.fx)
                     }
                 }
        secret <- w.money.transactions(
                    anna,
                    Filter(None, None, Some("note"), year.from, year.to, 1000)
                  )
      } yield assertTrue(
        wrong.isEmpty,
        secret.nonEmpty,
        secret.forall(t => w.ids(anna)(t.walletId))
      )
    },
    test("the insights are those of the single transactions") {
      for {
        w      <- world
        checks <- ZIO.foreach(
                    for {
                      user     <- List(eve, anna)
                      currency <- List(usd, eur, gbp)
                      period   <- List(year, spring)
                    } yield (user, currency, period)
                  ) { (user, currency, p) =>
                    val some          = Some(w.visible(user).take(1).map(_.id))
                    val pairs         = w.entries(user, currency)
                    val es            = pairs.map(_._2)
                    def in(q: Period) = pairs.filter((_, e) => q.contains(e.date))
                    val month         = YearMonth.of(2026, 4)
                    val april         = Period(month.atDay(1), month.atEndOfMonth)
                    val largest       = in(april)
                      .filter(_._2.kind == CategoryKind.Expense)
                      .groupMapReduce(_._1)(_._2.amountMinor)(_ + _)
                      .maxByOption(_._2)
                      .map(_._1)
                    val only = InMemoryReports
                      .entries(
                        w.seen(user).filter(t => some.exists(_.contains(t.walletId))),
                        w.byId(user),
                        w.fx,
                        currency
                      )
                      .getOrElse(Nil)
                      .filter((_, e) => p.contains(e.date))
                    val moved = InMemoryReports
                      .transferEntries(w.seen(user), w.byId(user), w.fx, currency)
                      .getOrElse(Nil)
                      .map(_._2)
                    val dates = (1 to 12).toList.map(YearMonth.of(2026, _).atEndOfMonth)
                    for {
                      summary  <- w.insights.summary(user, p, currency, None)
                      partly   <- w.insights.summary(user, p, currency, some)
                      spending <-
                        w.insights.categories(user, p, CategoryKind.Expense, currency, None)
                      earning <- w.insights.categories(user, p, CategoryKind.Income, currency, None)
                      trends  <- ZIO.foreach(Bucket.values.toList)(b =>
                                  w.insights.trend(user, p, b, currency, None).map(b -> _)
                                )
                      compared <- w.insights.compare(user, p, currency)
                      flow     <- w.insights.cashflow(user, p, currency)
                      tagged   <- w.insights.tags(user, p, Nil, currency, transfers = true)
                      recap    <- w.insights.recap(user, month, currency)
                      history  <- w.insights.balanceHistory(user, year, currency)
                    } yield List(
                      "summary" -> (summary == Reports
                        .summary(es, p, currency, in(p).map(_._1).distinct.size)),
                      "summary of a wallet" -> (partly == Reports
                        .summary(only.map(_._2), p, currency, only.map(_._1).distinct.size)),
                      "spending" -> (sortedTotals(spending) == sortedTotals(
                        Reports.byCategory(es, p, CategoryKind.Expense, w.categories)
                      )),
                      "earning" -> (sortedTotals(earning) == sortedTotals(
                        Reports.byCategory(es, p, CategoryKind.Income, w.categories)
                      )),
                      "trend"    -> trends.forall((b, points) => points == Reports.trend(es, p, b)),
                      "compare"  -> (compared.toSet == Reports.compare(es, p, w.categories).toSet),
                      "cashflow" -> (flow.toSet == Reports.cashflow(es, p, w.categories).toSet),
                      "tags"     -> (tagged.toSet == Reports
                        .byTag(es ++ moved, p, if (user == eve) w.tags else Nil)
                        .toSet),
                      "recap" -> (recap.copy(topCategories = Nil) == Reports
                        .recap(
                          es,
                          month,
                          w.categories,
                          currency,
                          in(april).map(_._1).distinct.size,
                          largest
                        )
                        .copy(topCategories = Nil)),
                      "history" -> (history == dates.map(d =>
                        d -> Reports
                          .balances(w.visible(user), w.seen(user), d, w.fx, currency)
                          .fold(_ => 0L, _.map(_.baseMinor).sum)
                      ))
                    ).collect { case (name, false) => s"$name $user $currency $p" }
                  }
      } yield assertTrue(checks.flatten.isEmpty)
    },
    test("budgets, objectives and the calendar are those of the single transactions") {
      for {
        w         <- world
        views     <- w.plans.budgets(eve, today)
        histories <-
          ZIO.foreach(w.budgets)(b => w.plans.budgetHistory(eve, b.id, today, 60).map(b -> _))
        averages <-
          ZIO.foreach(w.budgets)(b => w.plans.budgetAverages(eve, b.id, today, 3).map(b -> _))
        counted <-
          ZIO.foreach(w.budgets)(b => w.plans.budgetTransactions(eve, b.id, today).map(b -> _))
        none       <- w.plans.unbudgeted(eve, year, gbp)
        behind     <- w.plans.unbudgetedTransactions(eve, year, gbp)
        objectives <- w.plans.objectives(eve)
        calendar   <- w.plans.calendar(eve, spring, today, usd)
        entries     = List(usd, eur, gbp).map(c => c -> w.entries(eve, c)).toMap
        es          = (b: Budget) => entries(b.currency).map(_._2)
        inPounds    = entries(gbp).map(_._2)
        open        = Reports.unbudgetedEntries(w.budgets, inPounds, year, w.categories).toSet
        moves       =
          w.transactions.flatMap(t => Reports.effects(t).map((id, delta) => (id, t.date, delta)))
        expected = Calendars.build(
                     w.wallets,
                     moves.filter(!_._2.isAfter(spring.to)),
                     Nil,
                     entries(usd).map(_._2),
                     entries(usd).distinctBy(_._1).groupMapReduce(_._2.date)(_ => 1)(_ + _),
                     spring,
                     today,
                     w.fx,
                     usd
                   )
      } yield assertTrue(
        views.size == 3,
        views.forall(v => v.status == Reports.status(v.budget, es(v.budget), w.categories, today)),
        histories.forall((b, h) =>
          h.map(x => (x.period, x.spentMinor)) == Reports.history(b, es(b), w.categories, today, 60)
        ),
        averages.forall((b, a) => a == Reports.averages(b, es(b), w.categories, today, 3))
      ) && assertTrue(
        counted.forall { (b, found) =>
          val in = Reports.counted(b, es(b), found.period, w.categories).toSet
          found.transactions.map(_.id).toSet ==
            entries(b.currency).collect { case (id, e) if in(e) => id }.toSet
        },
        sortedTotals(none) == sortedTotals(
          Reports.unbudgeted(w.budgets, inPounds, year, w.categories)
        ),
        behind.transactions.map(_.id).toSet ==
          entries(gbp).collect { case (id, e) if open(e) => id }.toSet,
        behind.transactions.nonEmpty
      ) && assertTrue(
        objectives.size == 2,
        objectives.forall { found =>
          val o      = found.objective
          val linked = w.transactions.filter(_.objectiveId.contains(o.id))
          val sums   = linked.flatMap(t =>
            Reports
              .convert(w.fx, t.amountMinor, w.byId(eve)(t.walletId).currency, o.currency, t.date)
              .toOption
              .map(t.kind -> _)
          )
          linked.nonEmpty && found == Reports.objective(o, sums, linked.size)
        },
        Right(calendar) == expected
      )
    },
    test("a missing rate is an error only when a transaction needs it") {
      val chf    = CurrencyCode("CHF")
      val filter = Filter(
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
        w      <- world
        needed <- w.money.transactions(eve, filter).either
        other  <- w.money.transactions(eve, filter.copy(search = Some("nothing"))).either
        report <- w.insights.summary(eve, year, chf, None).either
      } yield assertTrue(
        needed.left.exists { case BudgetError.MissingFxRate(_, to) => to == chf; case _ => false },
        other == Right(Nil),
        report.left.exists { case BudgetError.MissingFxRate(_, to) => to == chf; case _ => false }
      )
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(2.minutes)

}
