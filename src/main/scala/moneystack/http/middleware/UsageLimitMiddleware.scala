package moneystack.http.middleware

import zio.*
import zio.http.{Handler, Method, Request, Response, Routes}

import moneystack.config.UsageConfig
import moneystack.repository.UsageRepository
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
    activeRequests: Ref[Map[Subject, Int]],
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
    intercept(routes)((user, _, work) => withPermit(user)(work))

  /**
    * Refuses changes once the user has stored as much as allowed. Reading and deleting still work,
    * so there is a way back. Requests at the same moment and a large file can go past the limit a
    * little: it protects the memory of the server, and is not a price.
    */
  def limitStorage(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] =
    intercept(routes)((user, request, work) =>
      ZIO
        .fail(StorageFull.response)
        .whenZIO(usage.storedBy(user).map(_.reaches(config.maxStored)))
        .when(isWrite(request.method)) *> work
    )

  private def intercept(routes: Routes[AccessTokenClaims, Response])(
      change: (
          Subject,
          Request,
          ZIO[Scope & AccessTokenClaims, Response, Response]
      ) => ZIO[Scope & AccessTokenClaims, Response, Response]
  ): Routes[AccessTokenClaims, Response] =
    routes.transform(handler =>
      Handler.scoped[AccessTokenClaims](
        Handler.fromFunctionZIO[Request](request =>
          ZIO.serviceWithZIO[AccessTokenClaims](claims =>
            change(claims.sub, request, handler(request))
          )
        )
      )
    )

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

  private def tryAcquire(user: Subject): UIO[Boolean] = activeRequests.modify { users =>
    val count = users.getOrElse(user, 0)
    if (count < config.maxRequests) (true, users.updated(user, count + 1)) else (false, users)
  }

  /**
    * A user without requests leaves nothing behind.
    */
  private def release(user: Subject): UIO[Unit] =
    activeRequests.update(_.updatedWith(user)(_.map(_ - 1).filter(_ > 0)))

}

object UsageLimitMiddleware {

  // zio-http has none for its methods
  private given CanEqual[Method, Method] = CanEqual.derived

  private def isWrite(method: Method): Boolean = method != Method.GET && method != Method.DELETE

  private val StorageFull: ApiError =
    ApiError.Conflict("You have stored as much as one user can. Delete something first")

  val layer: URLayer[UsageRepository & UsageConfig, UsageLimitMiddleware] =
    ZLayer.fromZIO(
      for {
        usageRepository <- ZIO.service[UsageRepository]
        usageConfig     <- ZIO.service[UsageConfig]
        made            <- make(usageRepository, usageConfig)
      } yield made
    )

  /**
    * One that counts by itself.
    */
  def make(usageRepository: UsageRepository, usageConfig: UsageConfig): UIO[UsageLimitMiddleware] =
    Ref
      .make(Map.empty[Subject, Int])
      .map(new UsageLimitMiddleware(_, usageRepository, usageConfig))

}
