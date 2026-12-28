package moneystack.prices

import java.time.{LocalDate, ZoneOffset}
import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.Client
import zio.test.*

import moneystack.coingecko.CoinGeckoClient
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{PriceProvider, PriceRequest, ProviderSymbol}
import moneystack.model.portfolio.PortfolioApi.ClosePrice
import moneystack.prices.PriceClient.Failure
import moneystack.yahoofinance.YahooFinanceClient
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}
import resourceserver.testkit.TestHttpsServer
import resourceserver.testkit.TestHttpsServer.{Answer, Received}

/**
  * What is asked of the two providers, and what is made of their answers.
  */
object PriceClientSpec extends ZIOSpecDefault {

  private val today = LocalDate.of(2026, 6, 15)

  private def request(
      provider: PriceProvider,
      symbol: ProviderSymbol,
      from: LocalDate = today.minusDays(10)
  ) = PriceRequest(provider, symbol, CurrencyCode.USD, from)

  /**
    * A client of a server with this answer.
    */
  private def connected(answer: Received => Answer) =
    for {
      testHttpsServer <- TestHttpsServer.start()(got => Some(answer(got)))
      client          <- CommonHttpClient.verifying(testHttpsServer.trust).build
    } yield (
      CommonHttpClient(client.get[Client], PositiveDuration(5, SECONDS), ByteLimit(100000)),
      HttpsUrl.assume(testHttpsServer.url(""))
    )

  private def second(date: LocalDate) = date.atTime(14, 0).toEpochSecond(ZoneOffset.UTC)
  private def milli(date: LocalDate)  = date.atStartOfDay.toEpochSecond(ZoneOffset.UTC) * 1000

  private def chart(price: String) =
    s"""{"chart":{"result":[{"meta":{"currency":"USD","exchangeTimezoneName":"UTC"},
       |"timestamp":[${second(today.minusDays(11))},${second(
        today
      )}],"indicators":{"quote":[{"close":[1,$price]}]}}]}}""".stripMargin

  def spec = suite("PriceClient")(
    test("Yahoo Finance: asks for the days until now with the splits, and leaves out earlier days") {
      for {
        asked                 <- Ref.make[Option[Received]](None)
        runtime               <- ZIO.runtime[Any]
        (httpClient, address) <- connected { got =>
                                   Unsafe.unsafe(implicit unsafe =>
                                     runtime.unsafe.run(asked.set(Some(got))).getOrThrow()
                                   )
                                   Answer(200, chart("12.5"))
                                 }
        found <- YahooFinanceClient(httpClient, address)
                   .prices(request(PriceProvider.Yahoo, ProviderSymbol("^GSPC")))
        got <- asked.get.someOrFailException
      } yield assertTrue(
        found == List(ClosePrice(today, BigDecimal("12.5"))),
        got.path == "/v8/finance/chart/^GSPC",
        got.query.contains("events=split"),
        got.query.contains(
          s"period1=${today.minusDays(11).atStartOfDay.toEpochSecond(ZoneOffset.UTC)}"
        ),
        got.headers.contains("user-agent")
      )
    },
    test("CoinGecko: the price at midnight is that of the day before") {
      for {
        (httpClient, address) <-
          connected(got =>
            if (
              got.path == "/api/v3/coins/bitcoin/market_chart" &&
              got.query == "vs_currency=usd&days=11&interval=daily" &&
              got.headers.get("x-cg-demo-api-key").contains("CG-secret")
            )
              Answer(
                200,
                s"""{"prices":[[${milli(today)},48000.123456789012],[${milli(
                    today
                  ) + 3600000},48500],[${milli(today.minusDays(1))},null]],"market_caps":[]}"""
              )
            else Answer(500, "")
          )
        found <- CoinGeckoClient(httpClient, Some(Config.Secret("CG-secret")), address)
                   .prices(request(PriceProvider.CoinGecko, ProviderSymbol("bitcoin")))
      } yield assertTrue(
        found == List(
          ClosePrice(today.minusDays(1), BigDecimal("48000.1234567890")),
          ClosePrice(today, BigDecimal(48500).setScale(10))
        )
      )
    },
    test("CoinGecko: never asks for more than a year, which is not free") {
      for {
        (httpClient, address) <-
          connected(got =>
            if (got.query.contains("&days=365&")) Answer(200, """{"prices":[]}""")
            else Answer(401, "")
          )
        found <-
          CoinGeckoClient(httpClient, None, address).prices(
            request(PriceProvider.CoinGecko, ProviderSymbol("bitcoin"), today.minusYears(5))
          )
      } yield assertTrue(found.isEmpty)
    },
    test("both say why there is no price") {
      def failures(status: Int, headers: Map[String, String] = Map.empty) =
        connected(_ => Answer(status, "{}", headers)).flatMap((httpClient, address) =>
          YahooFinanceClient(httpClient, address)
            .prices(request(PriceProvider.Yahoo, ProviderSymbol("X")))
            .flip <*>
            CoinGeckoClient(httpClient, None, address)
              .prices(request(PriceProvider.CoinGecko, ProviderSymbol("x")))
              .flip
        )
      for {
        unknown <- failures(404)
        many    <- failures(429, Map("Retry-After" -> "7"))
        broken  <- failures(500)
        wrong   <- failures(400)
        moved   <- failures(302, Map("Location" -> "/other"))
      } yield assertTrue(
        unknown == (Failure.UnknownSymbol, Failure.UnknownSymbol),
        many == (
          Failure.TooManyRequests(Some(7.seconds)),
          Failure.TooManyRequests(Some(7.seconds))
        ),
        broken == (Failure.Refused(500), Failure.Refused(500)),
        wrong == (Failure.Refused(400), Failure.OtherCurrency),
        moved == (Failure.Refused(302), Failure.Refused(302))
      )
    },
    test("a symbol can't lead to another address") {
      assertTrue(
        List("../x", "a/b", "..", ".", "a?b", "a#b", "a b", "a%2f", "", "x" * 101)
          .forall(ProviderSymbol.option(_).isEmpty),
        List("VOD.L", "^GSPC", "BTC-USD", "EURUSD=X", "bitcoin", "0x").forall(
          ProviderSymbol.option(_).isDefined
        )
      )
    }
  ) @@ TestAspect.before(
    TestClock.setTime(today.atTime(15, 0).toInstant(ZoneOffset.UTC))
  )

}
