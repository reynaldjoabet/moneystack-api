package moneystack.client.coingecko

import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{LocalTime, ZoneOffset}
import java.time.temporal.ChronoUnit.DAYS
import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.{Client, Headers}

import moneystack.model.JsonCodecs.decimal
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import moneystack.client.prices.PriceClient
import moneystack.model.portfolio.{ClosePrice, PriceRequest}
import moneystack.model.JsonCodecs
import resourceserver.infra.HttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, NonNegativeDuration}

/**
  * Loads the prices of crypto currencies from CoinGecko, at most those of the last year: older ones
  * are only for customers who pay.
  *
  * @param apiKey
  *   of the free plan. Without one, CoinGecko answers fewer requests in a minute
  * @param address
  *   where the service is; only tests use another
  */
final class CoinGeckoClient(
    httpClient: HttpClient,
    apiKey: Option[Config.Secret],
    address: HttpsUrl = CoinGeckoClient.Address
) extends PriceClient {

  import CoinGeckoClient.*

  // The free plan answers 30 requests in a minute, and somebody without a key about 5
  val pause: Duration = if (apiKey.isDefined) 2500.millis else 13.seconds

  def prices(priceRequest: PriceRequest): IO[PriceClient.Failure, List[ClosePrice]] =
    for {
      now    <- Clock.instant
      today   = now.atZone(ZoneOffset.UTC).toLocalDate
      days    = DAYS.between(priceRequest.from, today).max(1L).min(MaxDays) + 1L
      answer <- httpClient
                  .get(
                    HttpsUrl.assume(
                      s"$address/api/v3/coins/${URLEncoder.encode(priceRequest.providerSymbol, UTF_8)}/market_chart" +
                        s"?vs_currency=${priceRequest.currency.toLowerCase}&days=$days&interval=daily"
                    ),
                    Headers.fromIterable(
                      apiKey
                        .map(key => zio.http.Header.Custom("x-cg-demo-api-key", key.stringValue))
                    )
                  )
                  .mapError(PriceClient.Failure.Unreachable(_))
      _ <- ZIO
             .fail(
               // The only thing that we can ask wrongly here is the currency
               if (answer.status == 400) PriceClient.Failure.OtherCurrency
               else PriceClient.refusal(answer)
             )
             .unless(answer.status == 200)
      closePrices <- ZIO.fromEither(read(answer.body.toArray))
    } yield PriceClient.onePerDay(priceRequest.from, closePrices)

}

object CoinGeckoClient {

  private val Address: HttpsUrl = HttpsUrl("https://api.coingecko.com")

  private val MaxDays = 364L

  // A year of days has about 60 KB
  private val Timeout  = NonNegativeDuration(20, SECONDS)
  private val MaxBytes = ByteLimit(1024 * 1024)

  /**
    * @param client
    *   from [[HttpClient.verifying]]
    */
  def withLimits(client: Client, apiKey: Option[Config.Secret]): CoinGeckoClient =
    CoinGeckoClient(HttpClient(client, Timeout, MaxBytes), apiKey)

  // Pairs of a time in milliseconds and the price then
  private final case class MarketChart(prices: List[(BigDecimal, Option[BigDecimal])])
  private given marketChartDecoder: JsonValueCodec[MarketChart] = JsonCodecs.decoder[MarketChart]

  // PostgreSQL keeps 10 decimals
  private val Decimals = 10

  /**
    * The price at midnight is the last one of the day before. The newest one is of now.
    */
  private def read(document: Array[Byte]): Either[PriceClient.Failure, List[ClosePrice]] =
    JsonCodecs
      .provider[MarketChart](document)
      .left
      .map(PriceClient.Failure.Malformed(_))
      .map(_.prices.collect { case (millis, Some(price)) =>
        val quoteTimeUtc = java.time.Instant.ofEpochMilli(millis.toLong).atZone(ZoneOffset.UTC)
        val date         =
          if (quoteTimeUtc.toLocalTime.equals(LocalTime.MIDNIGHT))
            quoteTimeUtc.toLocalDate.minusDays(1)
          else quoteTimeUtc.toLocalDate
        ClosePrice(date, price.setScale(Decimals, BigDecimal.RoundingMode.HALF_EVEN))
      })

}
