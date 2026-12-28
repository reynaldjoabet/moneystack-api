package moneystack.yahoofinance

import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.time.ZoneOffset
import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.{Client, Headers}

import moneystack.model.portfolio.PortfolioApi.ClosePrice
import moneystack.model.portfolio.PriceRequest
import moneystack.prices.PriceClient
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Loads the prices that Yahoo Finance draws its charts with. They need no key, but Yahoo doesn't
  * describe them, promises nothing about them, and can change or close them.
  *
  * @param address
  *   where the service is; only tests use another
  */
final class YahooFinanceClient(
    httpClient: CommonHttpClient,
    address: HttpsUrl = YahooFinanceClient.Address
) extends PriceClient {

  val pause: Duration = 150.millis

  def prices(priceRequest: PriceRequest): IO[PriceClient.Failure, List[ClosePrice]] =
    for {
      now <- Clock.instant
      // A day earlier, because the exchange can be in a time zone in which the day has begun already
      from    = priceRequest.from.minusDays(1).atStartOfDay(ZoneOffset.UTC).toEpochSecond
      symbol  = URLEncoder.encode(priceRequest.providerSymbol, UTF_8)
      answer <-
        httpClient
          .get(
            HttpsUrl.assume(
              s"$address/v8/finance/chart/$symbol?period1=$from&period2=${now.getEpochSecond}&interval=1d&events=split"
            ),
            // Without the name of a program, it answers 429
            Headers("User-Agent", "price-update/1.0")
          )
          .mapError(PriceClient.Failure.Unreachable(_))
      _           <- ZIO.fail(PriceClient.refusal(answer)).unless(answer.status == 200)
      closePrices <-
        ZIO.fromEither(YahooChart.read(answer.body.toArray, priceRequest.currency))
    } yield PriceClient.onePerDay(priceRequest.from, closePrices)

}

object YahooFinanceClient {

  private val Address: HttpsUrl = HttpsUrl("https://query1.finance.yahoo.com")

  // Ten years of days have about 0.4 MB
  private val Timeout  = PositiveDuration(20, SECONDS)
  private val MaxBytes = ByteLimit(4 * 1024 * 1024)

  /**
    * @param client
    *   from [[CommonHttpClient.verifying]]
    */
  def withLimits(client: Client): YahooFinanceClient =
    YahooFinanceClient(CommonHttpClient(client, Timeout, MaxBytes))

}
