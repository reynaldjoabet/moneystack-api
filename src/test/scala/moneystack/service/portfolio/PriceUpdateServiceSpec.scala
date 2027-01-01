package moneystack.service.portfolio

import java.time.{Instant, LocalDate}
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.client.prices.PriceClient
import moneystack.client.prices.PriceClient.Failure
import moneystack.model.{Period, Title}
import moneystack.model.error.ProviderFailed
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.repository.portfolio.{MarketRepository, PriceSourceRepository}
import moneystack.repository.UserDatabase
import moneystack.testkit.TestJobDatabase
import resourceserver.model.jose.Subject

/**
  * From the answers of a provider to the prices of the assets, with the database user that the job
  * has in production.
  */
object PriceUpdateServiceSpec extends ZIOSpecDefault {

  private val today: LocalDate = LocalDate.of(2026, 6, 15)
  private val lastYears        = Period(today.minusYears(5), today)
  private val apple            = ProviderSymbol("AAPL")

  /**
    * Answers with what the test says, and remembers what it was asked.
    */
  private final class TestPriceClient(
      asked: Ref[List[PriceRequest]],
      answer: PriceRequest => IO[Failure, List[ClosePrice]]
  ) extends PriceClient {

    val pause: Duration = Duration.Zero

    def prices(priceRequest: PriceRequest) =
      asked.update(_ :+ priceRequest) *> answer(priceRequest)

    val requests: UIO[List[PriceRequest]] = asked.get

  }

  private def testClient(answer: PriceRequest => IO[Failure, List[ClosePrice]]) =
    Ref.make(List.empty[PriceRequest]).map(TestPriceClient(_, answer))

  private final case class Databases(
      made: TestJobDatabase,
      job: UserDatabase,
      api: UserDatabase
  ) {

    val market: MarketRepository            = MarketRepository(api)
    val priceSources: PriceSourceRepository = PriceSourceRepository(api)

    def updateFrom(priceClient: PriceClient): IO[ProviderFailed, Int] =
      PriceUpdateService(
        PriceSourceRepository(job),
        Map(PriceProvider.Yahoo -> priceClient)
      ).update

  }

  private val databases =
    TestJobDatabase
      .scoped("_prices")
      .flatMap(made =>
        UserDatabase
          .make(made.job)
          .zipWith(UserDatabase.make(made.api))((job, api) => Databases(made, job, api))
      )

  private def asset(symbol: String, currency: CurrencyCode = CurrencyCode.USD) =
    Asset(
      AssetId(UUID.randomUUID()),
      Symbol.assume(symbol),
      Title("A"),
      AssetKind.Equity,
      currency,
      Instant.EPOCH,
      shared = true
    )

  private def source(assetId: AssetId, since: LocalDate, symbol: ProviderSymbol = apple) =
    PriceSource(assetId, PriceProvider.Yahoo, symbol, since, None, None, None)

  def spec = suite("PriceUpdateService")(
    test("asks once for an asset that many have, and gives each the days that it wants") {
      val shared = asset("AAPL")
      val own    = asset("APPLE").copy(shared = false)
      val euros  = asset("APC", CurrencyCode.EUR)
      val closes = List(
        ClosePrice(today.minusDays(3), BigDecimal(10)),
        ClosePrice(today.minusDays(1), BigDecimal(11)),
        ClosePrice(today, BigDecimal(12))
      )
      for {
        found <- databases
        _     <- found.market.createShared(shared) *> found.market.createShared(euros)
        _     <- found.market.createOwn(Subject("anna"), own)
        _     <- ZIO.foreachDiscard(
               List(
                 source(shared.id, today.minusDays(1)),
                 source(own.id, today.minusDays(5)),
                 source(euros.id, today.minusDays(2))
               )
             )(found.priceSources.save)
        client <- testClient(priceRequest =>
                    if (priceRequest.currency == CurrencyCode.USD) ZIO.succeed(closes)
                    else ZIO.fail(Failure.OtherCurrency)
                  )
        first        <- found.updateFrom(client)
        asked        <- client.requests
        again        <- found.updateFrom(client)
        askedAgain   <- client.requests.map(_.drop(2))
        quotes       <- found.market.quotes(List(shared.id, own.id, euros.id), lastYears)
        sharedSource <- found.priceSources.find(shared.id)
        euroSource   <- found.priceSources.find(euros.id)
      } yield assertTrue(
        first == 5,
        asked.map(r => s"${r.currency} ${r.from}").toSet ==
          Set(s"USD ${today.minusDays(5)}", s"EUR ${today.minusDays(2)}"),
        again == 0,
        // The newest price was from the middle of a day, so some days are asked for again
        askedAgain.find(_.currency == CurrencyCode.USD).map(_.from).contains(today.minusDays(5)),
        quotes.count(_.assetId == shared.id) == 2,
        quotes.count(_.assetId == own.id) == 3,
        !quotes.exists(_.assetId == euros.id),
        sharedSource.flatMap(_.loadedUntil).contains(today),
        sharedSource.flatMap(_.checkedAt).isDefined,
        sharedSource.flatMap(_.problem).isEmpty,
        euroSource.flatMap(_.problem).contains(PriceProblem.OtherCurrency),
        euroSource.flatMap(_.loadedUntil).isEmpty
      )
    },
    test("asks later only for the days since the last run, and corrects a price that changed") {
      val shared = asset("AAPL")
      for {
        found  <- databases
        _      <- found.market.createShared(shared)
        _      <- found.priceSources.save(source(shared.id, today.minusYears(1)))
        price  <- Ref.make(BigDecimal(10))
        client <- testClient(_ => price.get.map(close => List(ClosePrice(today, close))))
        _      <- found.updateFrom(client)
        _      <- price.set(BigDecimal(20))
        second <- found.updateFrom(client)
        asked  <- client.requests
        quotes <- found.market.quotes(List(shared.id), lastYears)
      } yield assertTrue(
        second == 1,
        asked.map(_.from.toString) == List("2025-06-15", "2026-06-05"),
        quotes.map(_.close.toInt) == List(20)
      )
    },
    test("a source that was added meanwhile and needs earlier days waits for the next run") {
      val early = asset("EARLY")
      val late  = asset("LATE")
      for {
        found  <- databases
        _      <- found.market.createShared(early) *> found.market.createShared(late)
        _      <- found.priceSources.save(source(late.id, today.minusDays(1)))
        client <- testClient(_ =>
                    found.priceSources
                      .save(source(early.id, today.minusDays(100)))
                      .as(List(ClosePrice(today, BigDecimal(1))))
                  )
        _           <- found.updateFrom(client)
        earlySource <- found.priceSources.find(early.id)
      } yield assertTrue(earlySource.exists(_.loadedUntil.isEmpty))
    },
    test("one wrong symbol does not stop the others, but a provider that is down is a failure") {
      val good = asset("GOOD")
      val bad  = asset("BAD")
      for {
        found  <- databases
        _      <- found.market.createShared(good) *> found.market.createShared(bad)
        _      <- found.priceSources.save(source(good.id, today, ProviderSymbol("GOOD")))
        _      <- found.priceSources.save(source(bad.id, today, ProviderSymbol("BAD")))
        partly <- testClient(priceRequest =>
                    if (priceRequest.providerSymbol == ProviderSymbol("BAD"))
                      ZIO.fail(Failure.UnknownSymbol)
                    else ZIO.succeed(List(ClosePrice(today, BigDecimal(1))))
                  )
        changed    <- found.updateFrom(partly)
        badSource  <- found.priceSources.find(bad.id)
        down       <- testClient(_ => ZIO.fail(Failure.Refused(403)))
        failure    <- found.updateFrom(down).flip
        kept       <- found.market.quotes(List(good.id), lastYears)
        goodSource <- found.priceSources.find(good.id)
      } yield assertTrue(
        changed == 1,
        badSource.flatMap(_.problem).contains(PriceProblem.UnknownSymbol),
        failure == ProviderFailed(PriceProvider.Yahoo),
        kept.size == 1,
        goodSource.flatMap(_.problem).contains(PriceProblem.NoAnswer),
        goodSource.flatMap(_.loadedUntil).contains(today)
      )
    },
    test("waits as long as the provider asks, and not for ever") {
      val shared = asset("AAPL")
      for {
        found   <- databases
        _       <- found.market.createShared(shared)
        _       <- found.priceSources.save(source(shared.id, today))
        client  <- testClient(_ => ZIO.fail(Failure.TooManyRequests(Some(1.second))))
        failure <- found.updateFrom(client).flip
        asked   <- client.requests
      } yield assertTrue(failure == ProviderFailed(PriceProvider.Yahoo), asked.size == 3)
    },
    test("the job can't read whose asset it is, and can't add an asset or change a source") {
      val shared   = asset("AAPL")
      val attempts = List(
        "SELECT * FROM portfolio.assets",
        "SELECT * FROM portfolio.own_assets",
        "SELECT * FROM portfolio.accounts",
        "SELECT * FROM budget.transactions",
        "DELETE FROM portfolio.quotes",
        "UPDATE portfolio.quotes SET quote_date = '2020-01-01'",
        "UPDATE portfolio.price_sources SET provider_symbol = 'X'",
        "DELETE FROM portfolio.price_sources"
      )
      for {
        found  <- databases
        _      <- found.market.createShared(shared)
        states <- ZIO.foreach(attempts)(found.made.refusals)
      } yield assertTrue(states.forall(_.contains(TestJobDatabase.InsufficientPrivilege)))
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.silentLogging

}
