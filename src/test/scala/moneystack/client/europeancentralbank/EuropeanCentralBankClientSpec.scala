package moneystack.client.europeancentralbank

import java.time.{LocalDate, ZoneOffset}
import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.{Client, ClientSSLConfig}
import zio.test.*

import moneystack.client.europeancentralbank.EuropeanCentralBankClient.Failure
import moneystack.testkit.JavaTimeEquality
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}
import resourceserver.testkit.TestHttpsServer
import resourceserver.testkit.TestHttpsServer.{Answer, Received}

object EuropeanCentralBankClientSpec extends ZIOSpecDefault with JavaTimeEquality {

  /**
    * A file with a rate of the dollar for each of these days.
    */
  private def file(dates: LocalDate*): String =
    dates
      .map(date => s"""<Cube time="$date"><Cube currency="USD" rate="1.1"/></Cube>""")
      .mkString("<Cube>", "", "</Cube>")

  private val today = Clock.currentDateTime.map(_.withOffsetSameInstant(ZoneOffset.UTC).toLocalDate)

  private def connected(trust: Option[ClientSSLConfig] = None)(
      answer: Received => Option[Answer]
  ) =
    for {
      testHttpsServer <- TestHttpsServer.start()(answer)
      client          <- CommonHttpClient.verifying(trust.getOrElse(testHttpsServer.trust)).build
    } yield EuropeanCentralBankClient(
      CommonHttpClient(client.get[Client], PositiveDuration(5, SECONDS), ByteLimit(2000)),
      HttpsUrl.assume(testHttpsServer.url("/rates"))
    )

  private def failure(answer: Answer) =
    connected()(_ => Some(answer)).flatMap(_.rates(None).flip)

  def spec = suite("EuropeanCentralBankClient")(
    test("asks for the last 90 days, or for all days and leaves out the earlier ones") {
      for {
        date                      <- today
        asked                     <- Queue.unbounded[String]
        runtime                   <- ZIO.runtime[Any]
        europeanCentralBankClient <-
          connected() { received =>
            Unsafe.unsafely {
              val _ = runtime.unsafe.run(asked.offer(s"${received.method} ${received.path}"))
            }
            Some(Answer(200, file(date, date.minusDays(1), date.minusDays(2))))
          }
        recent <- europeanCentralBankClient.rates(None)
        since  <- europeanCentralBankClient.rates(Some(date.minusDays(1)))
        paths  <- asked.takeAll
      } yield assertTrue(
        recent.map(_.date) == List(date, date.minusDays(1), date.minusDays(2)),
        since.map(_.date) == List(date, date.minusDays(1)),
        paths == Chunk("GET /rates/eurofxref-hist-90d.xml", "GET /rates/eurofxref-hist.xml")
      )
    },
    test("refuses another status, also with rates in the answer, and does not follow a redirect") {
      for {
        date     <- today
        problems <-
          ZIO.foreach(List(302, 404, 429, 503))(status =>
            failure(Answer(status, file(date), Map("Location" -> "https://localhost:1/")))
          )
      } yield assertTrue(
        problems == List(302, 404, 429, 503).map(Failure.Refused(_)),
        problems.map(_.isTemporary) == List(false, false, false, true)
      )
    },
    test("refuses a file that is not updated any more, and one from the future") {
      for {
        date   <- today
        newest <-
          connected()(_ => Some(Answer(200, file(date.minusDays(10))))).flatMap(_.rates(None))
        outdated <- failure(Answer(200, file(date.minusDays(11), date.minusDays(12))))
        // Not tomorrow, which it can become during the test
        future <- failure(Answer(200, file(date.plusDays(3), date)))
      } yield assertTrue(
        newest.size == 1,
        outdated == Failure.Outdated(date.minusDays(11)),
        future == Failure.Malformed("A day in the future"),
        !outdated.isTemporary,
        !future.isTemporary
      )
    },
    test("refuses an answer that is too large or is no file with rates") {
      for {
        tooLarge  <- failure(Answer(200, "<a>" + "x" * 2000))
        malformed <- failure(Answer(200, "<html>Maintenance</html>"))
      } yield assertTrue(
        tooLarge == Failure.Unreachable(CommonHttpClient.Failure.TooLarge),
        malformed == Failure.Malformed("No rates"),
        !tooLarge.isTemporary,
        !malformed.isTemporary
      )
    },
    test("refuses a server whose certificate is not trusted") {
      for {
        date                      <- today
        europeanCentralBankClient <-
          connected(Some(ClientSSLConfig.FromSystemTrustStore))(_ => Some(Answer(200, file(date))))
        found <- europeanCentralBankClient.rates(None).flip
      } yield assertTrue(found match {
        case Failure.Unreachable(CommonHttpClient.Failure.NoAnswer(_)) => true
        case _                                                         => false
      })
    }
  ) @@ TestAspect.withLiveClock

}
