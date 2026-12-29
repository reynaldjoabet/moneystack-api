package moneystack.infra

import java.time.{Instant, ZoneOffset}

import zio.*
import zio.test.*

object MicrosecondClockSpec extends ZIOSpecDefault {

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
    }
  )

}
