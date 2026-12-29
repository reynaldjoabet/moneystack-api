package moneystack.client.yahoofinance

import java.math.MathContext
import java.time.{DateTimeException, Instant, LocalDate, ZoneId}

import zio.json.{DeriveJsonDecoder, JsonDecoder}

import moneystack.client.prices.PriceClient.Failure
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.ClosePrice
import resourceserver.model.JsonReader

/**
  * The document with which Yahoo Finance answers. Only what we need of it, as plain values: Yahoo
  * doesn't say what they can be.
  */
object YahooChart {

  private final case class Document(chart: Chart)
  private final case class Chart(result: Option[List[Series]])

  private final case class Series(
      meta: Meta,
      timestamp: Option[List[Long]],
      events: Option[Events],
      indicators: Indicators
  )

  private final case class Meta(currency: Option[String], exchangeTimezoneName: String)
  private final case class Events(splits: Option[Map[String, Split]])
  private final case class Split(date: Long, numerator: BigDecimal, denominator: BigDecimal)
  private final case class Indicators(quote: List[Closes])
  private final case class Closes(close: Option[List[Option[BigDecimal]]])

  private given JsonDecoder[Closes]     = DeriveJsonDecoder.gen[Closes]
  private given JsonDecoder[Indicators] = DeriveJsonDecoder.gen[Indicators]
  private given JsonDecoder[Split]      = DeriveJsonDecoder.gen[Split]
  private given JsonDecoder[Events]     = DeriveJsonDecoder.gen[Events]
  private given JsonDecoder[Meta]       = DeriveJsonDecoder.gen[Meta]
  private given JsonDecoder[Series]     = DeriveJsonDecoder.gen[Series]
  private given JsonDecoder[Chart]      = DeriveJsonDecoder.gen[Chart]
  private given JsonDecoder[Document]   = DeriveJsonDecoder.gen[Document]

  // Some exchanges name their prices in the hundredth of the currency
  private val Hundredths = Map("GBp" -> "GBP", "GBX" -> "GBP", "ZAc" -> "ZAR", "ILA" -> "ILS")

  // Yahoo sends 342.01 as 342.010009765625, because it keeps 32-bit numbers, which hold 7 digits
  private val Precision = MathContext(7)

  /**
    * The prices as they were on each day. Yahoo divides those before a split by its ratio, which is
    * undone here. All splits until now must be in the document.
    */
  def read(document: Array[Byte], currency: CurrencyCode): Either[Failure, List[ClosePrice]] =
    for {
      parsed <- JsonReader.read[Document](document).left.map(Failure.Malformed(_))
      series <- parsed.chart.result.flatMap(_.headOption).toRight(Failure.UnknownSymbol)
      name    = series.meta.currency.getOrElse("")
      _      <- Either.cond(
             Hundredths.getOrElse(name, name) == (currency: String),
             (),
             Failure.OtherCurrency
           )
      zone <- try Right(ZoneId.of(series.meta.exchangeTimezoneName))
              catch {
                case _: DateTimeException => Left(Failure.Malformed("An unknown time zone"))
              }
      times  = series.timestamp.getOrElse(Nil)
      closes = series.indicators.quote.headOption.flatMap(_.close).getOrElse(Nil)
      _     <- Either.cond(
             times.size == closes.size,
             (),
             Failure.Malformed("Not as many prices as days")
           )
      splits = series.events.flatMap(_.splits).fold(Nil)(_.values.toList)
      _     <- Either.cond(
             splits.forall(split => split.numerator > 0 && split.denominator > 0),
             (),
             Failure.Malformed("An impossible split")
           )
    } yield {
      def day(second: Long): LocalDate = Instant.ofEpochSecond(second).atZone(zone).toLocalDate
      val splitDays                    =
        splits.map(split => day(split.date) -> split.numerator / split.denominator)
      times.zip(closes).collect { case (second, Some(close)) =>
        val date     = day(second)
        val adjusted = splitDays.collect {
          case (splitDay, ratio) if splitDay.isAfter(date) => ratio
        }.product
        val price = close.round(Precision) * adjusted
        ClosePrice(date, if (Hundredths.contains(name)) price / 100 else price)
      }
    }

}
