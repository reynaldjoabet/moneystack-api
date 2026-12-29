package moneystack

import java.time.{Instant, ZoneOffset}

import zio.*
import zio.test.*

import moneystack.testkit.{TestApiServer, TestAttachmentStorage, TestUser}
import resourceserver.testkit.TestDatabase

object MicrosecondClockSpec extends ZIOSpecDefault {

  // The real time, always with nanoseconds: the clock of macOS has none, so tests there would not see a mistake
  private val nanosecondClock = Clock.ClockJava(
    java.time.Clock.offset(
      java.time.Clock.tick(java.time.Clock.systemUTC, java.time.Duration.ofNanos(1000)),
      java.time.Duration.ofNanos(789)
    )
  )

  private def values(name: String, body: String): List[String] =
    s""""$name":"([^"]+)"""".r.findAllMatchIn(body).flatMap(m => Option(m.group(1))).toList

  def spec = suite("MicrosecondClock")(
    test("times have microseconds, and are never later than the real one") {
      val now = Instant.parse("2026-01-05T10:00:00.123456789Z")
      ZIO.withClock(Clock.ClockJava(java.time.Clock.fixed(now, ZoneOffset.UTC)))(
        ZIO.scoped(
          for {
            _         <- MicrosecondClock.scoped
            instant   <- Clock.instant
            dateTime  <- Clock.currentDateTime
            local     <- Clock.localDateTime
            javaClock <- Clock.javaClock
            inFiber   <- Clock.instant.fork.flatMap(_.join)
          } yield assertTrue(
            instant.toString == "2026-01-05T10:00:00.123456Z",
            dateTime.toString == "2026-01-05T10:00:00.123456Z",
            local.toString == "2026-01-05T10:00:00.123456",
            javaClock.instant().toString == "2026-01-05T10:00:00.123456Z",
            inFiber.toString == "2026-01-05T10:00:00.123456Z"
          )
        )
      )
    },
    test("waiting and measuring are those of the clock below") {
      ZIO.scoped(
        for {
          _       <- MicrosecondClock.scoped
          start   <- Clock.nanoTime
          waiting <- ZIO.sleep(1.hour).fork
          _       <- TestClock.adjust(1.hour)
          _       <- waiting.join
          end     <- Clock.nanoTime
        } yield assertTrue(end - start == 1.hour.toNanos)
      )
    },
    test("what a request makes has the same time in its answer as when it is read later") {
      ZIO.withClock(nanosecondClock)(
        for {
          database <- TestDatabase.scoped()
          storage  <- TestAttachmentStorage.scoped
          server   <- TestApiServer.start(Some(database), attachmentStorage = Some(storage))
          anna      = TestUser(
                   server,
                   "anna",
                   "portfolio:read portfolio:write budget:read budget:write"
                 )
          budgetAccount <- anna(
                             "POST",
                             "/budget/accounts",
                             """{"name":"A","kind":"cash","currency":"USD"}"""
                           )
          budgetAccounts    <- anna("GET", "/budget/accounts")
          investmentAccount <- anna(
                                 "POST",
                                 "/portfolio/accounts",
                                 """{"name":"A","kind":"brokerage","currency":"USD"}"""
                               )
          investmentAccounts <- anna("GET", "/portfolio/accounts")
          transaction        <-
            anna(
              "POST",
              "/budget/transactions",
              s"""{"budgetAccountId":"${values(
                  "id",
                  budgetAccount.body
                ).mkString}","kind":"expense","amountMinor":5,"date":"2026-01-05","title":"T"}"""
            ).map(reply => values("id", reply.body).take(1).mkString)
          attachment  <- anna("POST", s"/budget/transactions/$transaction/attachments", "%PDF-1")
          attachments <- anna("GET", s"/budget/attachments?transaction=$transaction")
          made         = List(budgetAccount, investmentAccount, attachment)
          read         = List(budgetAccounts, investmentAccounts, attachments)
        } yield assertTrue(
          made.map(_.status) == List(201, 201, 201),
          made.forall(reply => values("createdAt", reply.body).sizeIs == 1),
          made.map(reply => values("createdAt", reply.body)) ==
            read.map(reply => values("createdAt", reply.body))
        )
      )
    } @@ TestAspect.withLiveRandom @@ TestAspect.silentLogging @@ TestAspect.timeout(1.minute)
  )

}
