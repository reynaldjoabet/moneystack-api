package bench

import java.time.{Instant, LocalDate}
import java.util.concurrent.TimeUnit
import java.util.UUID

import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.model.portfolio.*
import moneystack.model.Title
import org.openjdk.jmh.annotations.*
import resourceserver.model.jose.Subject

/**
  * What the reports of the portfolio calculate after everything is loaded: 5 years of one account
  * that bought 40 assets in 3 currencies, 2,500 times.
  */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
class PortfolioBench {

  private val from       = LocalDate.of(2022, 1, 1)
  private val dayCount   = 1800
  private val currencies = Vector(CurrencyCode.USD, CurrencyCode.EUR, CurrencyCode.GBP)

  private def day(number: Int) = from.plusDays(number.toLong)

  private val assets = Vector.tabulate(40)(n =>
    Asset(
      AssetId.assume(UUID(1L, n.toLong)),
      Symbol.assume(s"SYM$n"),
      Title.assume(s"Company $n"),
      AssetKind.Equity,
      currencies(n % 3),
      Instant.EPOCH,
      shared = true
    )
  )

  private val investmentAccount = InvestmentAccount(
    InvestmentAccountId.assume(UUID(2L, 0L)),
    Subject.assume("anna"),
    Title("Broker"),
    AccountKind.Brokerage,
    Tracking.Activities,
    CurrencyCode.USD,
    None,
    true,
    Instant.EPOCH
  )

  private val activities = List.tabulate(2500) { n =>
    val asset = assets(n % 40)
    Activity(
      ActivityId.assume(UUID(3L, n.toLong)),
      investmentAccount.id,
      Some(asset.id),
      ActivityType.Buy,
      day(n * dayCount / 2500),
      Some(BigDecimal(1 + n % 5)),
      Some(BigDecimal(60 + n % 40)),
      None,
      BigDecimal(0),
      asset.currency,
      false,
      None,
      None,
      None,
      Instant.EPOCH
    )
  }

  private val quotes = for {
    asset  <- assets.toList
    number <- (0 to dayCount).toList
  } yield Quote(asset.id, day(number), BigDecimal(5000 + number % 700) / 100)

  // Of the euro only, as the European Central Bank publishes them
  private val fxQuotes = for {
    currency <- List(CurrencyCode.USD, CurrencyCode.GBP)
    number   <- (0 to dayCount).toList
  } yield FxQuote(CurrencyCode.EUR, currency, day(number), BigDecimal(8000 + number % 900) / 10000)

  private val valuationScope = ValuationScope(
    List(investmentAccount),
    Map(investmentAccount.id -> activities),
    Map.empty
  )

  private val replayContext = ReplayContext(
    assets.map(asset => asset.id -> asset).toMap,
    PriceTable(quotes),
    FxTable(fxQuotes),
    CurrencyCode.USD
  )

  private val balanceScope = ValuationScope(
    List(investmentAccount.copy(tracking = Tracking.Balances)),
    Map.empty,
    Map(investmentAccount.id -> List.tabulate(dayCount / 7) { n =>
      BalanceSnapshot(investmentAccount.id, day(n * 7), BigDecimal(n * 11), BigDecimal(n * 10))
    })
  )

  @Benchmark
  def valueWeeklyBalances(): Any =
    Valuation.dailyValues(balanceScope, replayContext, from, day(dayCount))

  private val dailyValues =
    Valuation.dailyValues(valuationScope, replayContext, from, day(dayCount)).getOrElse(Nil)

  @Benchmark
  def valueEveryDayOf5Years(): Any =
    Valuation.dailyValues(valuationScope, replayContext, from, day(dayCount))

  @Benchmark
  def valueOneDay(): Any =
    Valuation.dailyValues(valuationScope, replayContext, day(dayCount), day(dayCount))

  @Benchmark
  def makePriceTable(): Any = PriceTable(quotes)

  @Benchmark
  def makeFxTable(): Any = FxTable(fxQuotes)

  @Benchmark
  def measureReturns(): Any = Performance.measure(dailyValues)

  @Benchmark
  def performanceReport(): Any =
    Performance.report(CurrencyCode.USD, dailyValues)

}
