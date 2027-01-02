package moneystack.http.middleware

import java.util.concurrent.ConcurrentHashMap

import zio.*
import zio.http.{Method, Response, Routes}

import moneystack.config.UsageConfig
import moneystack.repository.{UsageRepository, UserDatabase}
import resourceserver.http.error.ApiError
import resourceserver.http.middleware.LargeResponseMiddleware
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

/**
  * What one user may take of the server. The limit of the server itself is for all requests
  * together, and the one of the proxy for each address, so without this one user could keep
  * everyone else out with a few slow reports.
  *
  * Each server counts the requests that it works on itself.
  */
final class UsageLimitMiddleware private (
    activeRequests: ConcurrentHashMap[Subject, Integer],
    usage: UsageRepository,
    config: UsageConfig
) {

  import UsageLimitMiddleware.{isWrite, StorageFull}

  /**
    * One request more than allowed is refused at once: 503 and `Retry-After`, as when the whole
    * server is busy.
    */
  def limitRequests(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] =
    UserRequests.intercept(routes)((user, request, work) =>
      withPermit(user)(work(request).catchSomeDefect {
        case error if error eq UserDatabase.BeingDeleted =>
          ZIO.fail(
            ApiError
              .Conflict("All your data is being deleted. Try again when that is done")
              .response
          )
      })
    )

  /**
    * Refuses changes once the user has stored as much as allowed. Reading and deleting still work,
    * so there is a way back. Requests at the same moment and a large file can go past the limit a
    * little: it protects the memory of the server, and is not a price.
    */
  def limitStorage(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] = {
    val (writes, reads) = routes.routes.partition(route => isWrite(route.routePattern.method))
    val limitedWrites   =
      if (writes.isEmpty) Routes.empty
      else
        UserRequests.intercept(Routes.fromIterable(writes))((user, request, work) =>
          ZIO
            .fail(StorageFull.response)
            .whenZIO(usage.storedBy(user).map(_.reaches(config.maxStored))) *> work(request)
        )
    if (reads.isEmpty) limitedWrites
    else Routes.fromIterable(reads) ++ limitedWrites
  }

  /**
    * The place is given back when the work ends in any way, but after a large answer only when it
    * is sent or can't be sent any more. Otherwise one user could ask for many of them, read none,
    * and take all the room for unsent answers.
    */
  private def withPermit[R](user: Subject)(
      work: ZIO[R, Response, Response]
  ): ZIO[R & Scope, Response, Response] =
    ZIO.uninterruptibleMask(restore =>
      tryAcquire(user).flatMap { acquired =>
        if (acquired)
          restore(work).onExit {
            // The scope of the request. If it is closed already, the place is given back at once
            case Exit.Success(answer) if LargeResponseMiddleware.isLargeBufferedResponse(answer) =>
              ZIO.addFinalizer(release(user))
            case _ => release(user)
          }
        else
          // Not counted as `Busy`, or one user could set off the alert for a server that is too small
          ZIO.logInfo("Request refused, the user has too many at once") *>
            ZIO.fail(ApiError.Overloaded(ApiError.OverloadReason.Concurrency).response)
      }
    )

  private def tryAcquire(user: Subject): UIO[Boolean] = ZIO.succeed {
    var acquired = false
    val _        = activeRequests.compute(
      user,
      (_, current) => {
        val count = if (current == null) 0 else current.intValue
        if (count < config.maxRequests) {
          acquired = true
          Integer.valueOf(count + 1)
        } else current
      }
    )
    acquired
  }

  /**
    * A user without requests leaves nothing behind.
    */
  private def release(user: Subject): UIO[Unit] = ZIO.succeed {
    val _ = activeRequests.compute(
      user,
      (_, current) =>
        if (current == null) null
        else {
          val next = current.intValue - 1
          if (next > 0) Integer.valueOf(next) else null
        }
    )
  }

}

object UsageLimitMiddleware {

  // zio-http has none for its methods
  private given CanEqual[Method, Method] = CanEqual.derived

  private def isWrite(method: Method): Boolean = method != Method.GET && method != Method.DELETE

  private val StorageFull: ApiError =
    ApiError.Conflict("You have stored as much as one user can. Delete something first")

  val layer: URLayer[UsageRepository & UsageConfig, UsageLimitMiddleware] =
    ZLayer.fromZIO(ZIO.fromFunctionZIO(make))

  /**
    * One that counts by itself.
    */
  def make(usageRepository: UsageRepository, usageConfig: UsageConfig): UIO[UsageLimitMiddleware] =
    ZIO.succeed(
      new UsageLimitMiddleware(
        new ConcurrentHashMap[Subject, Integer](),
        usageRepository,
        usageConfig
      )
    )

}
