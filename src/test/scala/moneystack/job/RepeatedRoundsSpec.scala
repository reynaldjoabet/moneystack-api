package moneystack.job

import java.util.concurrent.TimeoutException

import zio.*
import zio.test.*

/**
  * The loops of both workers: a round that hangs or crashes doesn't end them, and one that never
  * works does.
  */
object RepeatedRoundsSpec extends ZIOSpecDefault {

  private val Pause    = 10.seconds
  private val MaxRound = 1.minute

  private val loops: List[(String, UIO[Int] => Task[Nothing])] = List(
    "bank sync"     -> (BankSyncWorker.repeated("bank sync", 4, Pause, MaxRound)(_)),
    "notifications" -> (WorkerLoop("deliver", Pause, MaxRound).batches(20, Duration.Zero)(_))
  )

  // As when a call crashes at the moment that something else stops it
  private val crashAndInterruption: UIO[Nothing] =
    ZIO.failCause(Cause.die(IllegalStateException("crash")) && Cause.interrupt(FiberId.None))

  def spec = suite("Rounds of the workers")(
    test("a completed reminder scan waits 15 minutes even when it sent many reminders") {
      for {
        scans  <- Ref.make(0)
        loop   <- NotificationWorker.reminders.scheduled(scans.update(_ + 1).as(500)).fork
        _      <- TestClock.adjust(14.minutes)
        before <- scans.get
        _      <- TestClock.adjust(1.minute)
        after  <- scans.get
        _      <- loop.interrupt
      } yield assertTrue(before == 1, after == 2)
    },
    test("a full delivery batch continues immediately and an empty batch waits") {
      for {
        batches <- Ref.make(0)
        loop    <- NotificationWorker.deliveries
                  .batches(20, Duration.Zero)(
                    batches.updateAndGet(_ + 1).map(n => if (n == 1) 20 else 0)
                  )
                  .fork
        _      <- TestClock.adjust(9.seconds)
        before <- batches.get
        _      <- TestClock.adjust(1.second)
        after  <- batches.get
        _      <- loop.interrupt
      } yield assertTrue(before == 2, after == 3)
    },
    suite("retries")(
      loops.map((name, repeated) =>
        suite(name)(
          test("a round that hangs is stopped, and the next one follows") {
            for {
              started     <- Ref.make(0)
              interrupted <- Promise.make[Nothing, Unit]
              second      <- Promise.make[Nothing, Unit]
              round        = started.updateAndGet(_ + 1).flatMap {
                        case 1 => ZIO.never.onInterrupt(interrupted.succeed(()))
                        case _ => second.succeed(()).as(0)
                      }
              loop  <- repeated(round).fork
              _     <- TestClock.adjust(59.seconds)
              early <- interrupted.isDone
              _     <- TestClock.adjust(1.second)
              _     <- interrupted.await
              _     <- TestClock.adjust(30.seconds)
              _     <- second.await
              _     <- loop.interrupt
            } yield assertTrue(!early)
          },
          test("a crash together with an interruption is tried again") {
            for {
              started <- Ref.make(0)
              second  <- Promise.make[Nothing, Unit]
              round    = started.updateAndGet(_ + 1).flatMap {
                        case 1 => crashAndInterruption
                        case _ => second.succeed(()).as(0)
                      }
              loop <- repeated(round).fork
              _    <- TestClock.adjust(30.seconds)
              _    <- second.await
              _    <- loop.interrupt
            } yield assertCompletes
          },
          test("ends with the timeout when ten rounds in a row hang") {
            for {
              started <- Ref.make(0)
              loop    <- repeated(started.update(_ + 1) *> ZIO.never).fork
              _       <- TestClock.adjust(20.minutes)
              exit    <- loop.await
              count   <- started.get
            } yield assertTrue(
              count == 10,
              exit.causeOption.flatMap(_.failureOption).exists(_.isInstanceOf[TimeoutException])
            )
          }
        )
      )*
    )
  ) @@ TestAspect.silentLogging @@ TestAspect.timeout(30.seconds)

}
