package moneystack.job

import java.util.concurrent.TimeoutException

import zio.*

import resourceserver.infra.LogContext

/**
  * A completed scan waits the full interval. A full batch may have more work waiting.
  */
private[job] final case class WorkerLoop(name: String, pause: Duration, maxRound: Duration) {

  private val MaxFailures = 10

  def scheduled(round: UIO[Any]): Task[Nothing] =
    repeat(round.as(pause))

  def batches(size: Int, whenFull: Duration)(round: UIO[Int]): Task[Nothing] =
    repeat(round.map(count => if (count >= size) whenFull else pause))

  private def repeat(round: UIO[Duration]): Task[Nothing] = {
    val timed = round.disconnect.timeoutFail(
      TimeoutException(s"$name round timed out after $maxRound")
    )(maxRound)

    def next(failures: Int): Task[Nothing] =
      timed.foldCauseZIO(
        cause =>
          if (cause.isInterruptedOnly || failures + 1 >= MaxFailures) ZIO.refailCause(cause)
          else
            ZIO.logErrorCause("A round failed", cause) @@ LogContext.details("round" -> name) *>
              ZIO.sleep(pause.max(30.seconds)) *> next(failures + 1),
        delay => (if (delay.isZero) ZIO.yieldNow else ZIO.sleep(delay)) *> next(0)
      )
    next(0)
  }

}
