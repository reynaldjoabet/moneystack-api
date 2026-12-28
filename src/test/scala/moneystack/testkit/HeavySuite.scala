package moneystack.testkit

import java.util.concurrent.Semaphore

import zio.*
import zio.test.*

/**
  * For suites that keep the whole computer busy. Together they can slow PostgreSQL down so much
  * that a request takes longer than the server allows, and is answered with 503.
  */
object HeavySuite {

  // Not ZIO's, because each suite may have a runtime of its own
  private val permit = new Semaphore(1)

  /**
    * The suite waits until no other suite with this aspect runs. Put it last, outside the timeout,
    * so that the wait does not count. It works within one JVM: see `testTopology` in `build.sbt`.
    */
  val oneAtATime: TestAspectAtLeastR[Any] =
    TestAspect.aroundAllWith(ZIO.attemptBlockingInterrupt(permit.acquire()).orDie)(_ =>
      ZIO.succeed(permit.release())
    )

}
