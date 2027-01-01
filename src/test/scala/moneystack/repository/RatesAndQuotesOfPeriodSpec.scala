package moneystack.repository

import java.time.{Instant, LocalDate}
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.{Period, Title}
import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.model.portfolio.{Asset, AssetId, AssetKind, PriceTable, Quote, Symbol}
import moneystack.repository.budget.CatalogRepository
import moneystack.repository.money.FxRateQuery
import moneystack.repository.portfolio.MarketRepository
import resourceserver.infra.PostgresDatabase
import resourceserver.testkit.TestDatabase

/**
  * That a report gets the same rates and prices from those of its own days as from all there are.
  */
object RatesAndQuotesOfPeriodSpec extends ZIOSpecDefault {

  private val eur = CurrencyCode.EUR
  private val usd = CurrencyCode.USD
  private val gbp = CurrencyCode.GBP
  private val chf = CurrencyCode("CHF")
  private val jpy = CurrencyCode("JPY")

  private val currencies = List(eur, usd, gbp, chf, jpy)

  private def day(number: Int) = LocalDate.of(2026, 1, 1).plusDays(number.toLong)

  // Every third day, a pair that starts late, one that ends early, one rate the other way round, and one without the
  // euro. The yen has none
  private val fxQuotes =
    (0 to 60 by 3).map(n => FxQuote(eur, usd, day(n), BigDecimal(100 + n) / 100)).toList ++
      (30 to 60 by 7).map(n => FxQuote(eur, gbp, day(n), BigDecimal(50 + n) / 100)) ++
      (0 to 20 by 5).map(n => FxQuote(chf, eur, day(n), BigDecimal(80 + n) / 100)) ++
      List(FxQuote(gbp, chf, day(40), BigDecimal(2)))

  private val periods = for {
    from <- (-5 to 66 by 4).toList
    days <- List(0, 1, 9, 80)
  } yield Period(day(from), day(from + days))

  private def daysOf(period: Period) =
    List.tabulate(period.days.toInt)(n => period.from.plusDays(n.toLong))

  private val database = TestDatabase
    .scoped()
    .flatMap(made => PostgresDatabase.scoped(made.config))
    .flatMap(UserDatabase.make)

  def spec = suite("the rates and quotes of a period")(
    test("convert every amount as all rates would, in the budget and in the portfolio") {
      val all = FxTable(fxQuotes)
      for {
        api    <- database
        catalog = CatalogRepository(api)
        market  = MarketRepository(api)
        _      <- catalog.upsertRates(fxQuotes) *> market.upsertFxRates(fxQuotes)
        wrong  <- ZIO.foreach(periods) { period =>
                   for {
                     ofBudget    <- catalog.rates(currencies, period)
                     ofPortfolio <- ZIO.foreach(currencies)(base =>
                                      market.fxRates(base, currencies, period).map(base -> _)
                                    )
                   } yield
                     for {
                       date           <- daysOf(period)
                       from           <- currencies
                       (to, intoBase) <- ofPortfolio
                       expected        = all.rate(from, to, date)
                       found          <- List(ofBudget.rate(from, to, date), intoBase.rate(from, to, date))
                       if found != expected
                     } yield (period, from, to, date, expected, found)
                 }
      } yield assertTrue(wrong.flatten.isEmpty, all.rate(jpy, eur, day(9)).isEmpty)
    },
    test("reads only what the days need, and no rate twice") {
      for {
        api <- database
        _   <- CatalogRepository(api).upsertRates(fxQuotes)
        read = (from: Int, to: Int) =>
                 api
                   .connectWithoutUser(
                     FxRateQuery.ratesFor(
                       FxRateQuery.BudgetRates,
                       List(eur -> usd, eur -> usd, eur -> eur),
                       Period(day(from), day(to))
                     )
                   )
                   .map(_.map(_.date.toString).sorted)
        inside <- read(10, 16)
        before <- read(-9, -2)
        after  <- read(70, 80)
      } yield assertTrue(
        inside == List("2026-01-10", "2026-01-13", "2026-01-16", "2026-01-19"),
        before == List("2026-01-01"),
        after == List("2026-03-02")
      )
    },
    test("price every asset as all quotes would") {
      val assetIds = List.tabulate(3)(n => AssetId.assume(UUID(0L, n.toLong + 1)))
      val quotes   = assetIds.zipWithIndex.flatMap((assetId, index) =>
        // The last one has none
        if (index == 2) Nil
        else (index * 20 to 50 by index + 3).map(n => Quote(assetId, day(n), BigDecimal(n + 1)))
      )
      val all = PriceTable(quotes)
      for {
        api   <- database
        market = MarketRepository(api)
        _     <- ZIO.foreachDiscard(assetIds)(assetId =>
               market.createShared(
                 Asset(
                   assetId,
                   Symbol.assume(s"S${assetId.value.getLeastSignificantBits}"),
                   Title("A"),
                   AssetKind.Equity,
                   usd,
                   Instant.EPOCH,
                   shared = true
                 )
               )
             )
        _     <- market.upsertQuotes(None, quotes)
        wrong <- ZIO.foreach(periods)(period =>
                   market.quotes(assetIds, period).map { found =>
                     val prices = PriceTable(found)
                     for {
                       date    <- daysOf(period)
                       assetId <- assetIds
                       if prices.close(assetId, date) != all.close(assetId, date)
                     } yield (period, assetId, date)
                   }
                 )
        // Each asset on other days, and one day twice
        asked = for {
                  (assetId, index) <- assetIds.zipWithIndex
                  number           <- (-5 + index to 66 by 3).toList :+ (index - 5)
                } yield assetId -> day(number)
        latest    <- market.quotesOn(asked)
        latestOnes = PriceTable(latest)
      } yield assertTrue(
        wrong.flatten.isEmpty,
        asked.forall((assetId, date) =>
          latestOnes.close(assetId, date) == all.close(assetId, date)
        ),
        latest.distinct.sizeIs == latest.size
      )
    }
  ) @@ TestAspect.withLiveClock

}
