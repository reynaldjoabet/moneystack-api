package moneystack.infra

import java.time.{Instant, LocalDateTime, OffsetDateTime}
import java.time.temporal.ChronoUnit.MICROS

import zio.*

/**
  * A clock whose times have microseconds, as PostgreSQL keeps them. The clock of Linux has
  * nanoseconds: without this, the answer to a request that makes something would have another time
  * than the same thing when it is read later.
  *
  * Not used now: what answers a request comes from `RETURNING`, so it has the time that was stored.
  *
  * Waiting, and measuring how long something takes, are those of `clock`.
  */
final class MicrosecondClock(clock: Clock) extends Clock {

  // These two only count whole units since 1970
  def currentTime(unit: => java.util.concurrent.TimeUnit)(implicit trace: Trace): UIO[Long] =
    clock.currentTime(unit)

  def currentTime(
      unit: => java.time.temporal.ChronoUnit
  )(implicit trace: Trace, d: DummyImplicit): UIO[Long] = clock.currentTime(unit)

  def instant(implicit trace: Trace): UIO[Instant] = clock.instant.map(_.truncatedTo(MICROS))

  def currentDateTime(implicit trace: Trace): UIO[OffsetDateTime] =
    clock.currentDateTime.map(_.truncatedTo(MICROS))

  def localDateTime(implicit trace: Trace): UIO[LocalDateTime] =
    clock.localDateTime.map(_.truncatedTo(MICROS))

  def javaClock(implicit trace: Trace): UIO[java.time.Clock] =
    clock.javaClock.map(java.time.Clock.tick(_, java.time.Duration.of(1, MICROS)))

  def nanoTime(implicit trace: Trace): UIO[Long]                     = clock.nanoTime
  def scheduler(implicit trace: Trace): UIO[Scheduler]               = clock.scheduler
  def sleep(duration: => Duration)(implicit trace: Trace): UIO[Unit] = clock.sleep(duration)

}

object MicrosecondClock {

  /**
    * Puts it around the clock that is there, until the scope closes. Fibers that start meanwhile
    * have it too.
    */
  val scoped: URIO[Scope, Unit] =
    ZIO.clockWith(clock => ZIO.withClockScoped[Clock](MicrosecondClock(clock)))

}
