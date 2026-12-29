package moneystack.client.europeancentralbank

import java.time.{LocalDate, ZoneOffset}
import java.util.concurrent.TimeUnit.MINUTES

import zio.*
import zio.http.Client

import moneystack.model.money.FxQuote
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Loads the euro's reference rates, which the European Central Bank publishes on working days at
  * about 16:00 in Frankfurt. They are free and need no login.
  *
  * @param folder
  *   where the files are; only tests use another
  */
final class EuropeanCentralBankClient(
    httpClient: CommonHttpClient,
    folder: HttpsUrl = EuropeanCentralBankClient.Folder
) {

  import EuropeanCentralBankClient.*

  /**
    * What one euro was worth in each currency on each working day.
    *
    * @param since
    *   the first day, from the file with all rates since 1999, which has 8 MB. None for the last 90
    *   days
    */
  def rates(since: Option[LocalDate]): IO[Failure, List[FxQuote]] =
    for {
      url      <- ZIO.succeed(HttpsUrl.assume(s"$folder/${since.fold(LastDays)(_ => AllDays)}"))
      answer   <- httpClient.get(url).mapError(Failure.Unreachable(_))
      _        <- ZIO.fail(Failure.Refused(answer.status)).unless(answer.status == 200)
      fxQuotes <- ZIO
                    .fromEither(ReferenceRateFile.read(answer.body.toArray))
                    .mapError(Failure.Malformed(_))
      now   <- Clock.instant
      newest = fxQuotes.map(_.date).max
      today  = now.atZone(ZoneOffset.UTC).toLocalDate
      _     <- ZIO.fail(Failure.Malformed("A day in the future")).when(newest.isAfter(today))
      _     <- ZIO.fail(Failure.Outdated(newest)).when(newest.isBefore(today.minusDays(MaxAge)))
    } yield fxQuotes.filterNot(fxQuote => since.exists(fxQuote.date.isBefore))

}

object EuropeanCentralBankClient {

  private val Folder: HttpsUrl = HttpsUrl("https://www.ecb.europa.eu/stats/eurofxref")
  private val LastDays         = "eurofxref-hist-90d.xml"
  private val AllDays          = "eurofxref-hist.xml"

  // The longest pauses are those of Easter and Christmas, with 5 days
  private val MaxAge = 10L

  // The large file took a minute on a slow line, and grows by 0.3 MB in a year
  private val Timeout  = PositiveDuration(5, MINUTES)
  private val MaxBytes = ByteLimit(32 * 1024 * 1024)

  /**
    * With limits that fit the files.
    *
    * @param client
    *   from [[CommonHttpClient.verifying]]
    */
  def withLimits(client: Client): EuropeanCentralBankClient =
    EuropeanCentralBankClient(CommonHttpClient(client, Timeout, MaxBytes))

  enum Failure derives CanEqual {

    case Unreachable(cause: CommonHttpClient.Failure)
    case Refused(status: Int)

    /**
      * Not the file that we know.
      */
    case Malformed(problem: String)

    /**
      * The file is no longer updated.
      */
    case Outdated(newest: LocalDate)

  }

  object Failure {

    extension (failure: Failure) {

      /**
        * Whether it can go away within minutes. Not "too many requests" (429): the next run is
        * early enough.
        */
      def isTemporary: Boolean = failure match {
        case Unreachable(CommonHttpClient.Failure.TooLarge) => false
        case Unreachable(_)                                 => true
        case Refused(status)                                => status >= 500
        case Malformed(_) | Outdated(_)                     => false
      }

    }

  }

}
