package moneystack.http.middleware

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest

import zio.*
import zio.http.{Body, Header, MediaType, Method, Request, Response, Routes, Status}

import moneystack.model.RequestKey
import moneystack.repository.{KeyedRequest, RequestKeyRepository, StoredRequest, UserDatabase}
import resourceserver.http.error.ApiError
import resourceserver.infra.LogContext
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

/**
  * Does a `POST` with an `Idempotency-Key` once, however often it is sent. An app that got no
  * answer can send it again, without a second payment in the books.
  *
  * The header is that of draft-ietf-httpapi-idempotency-key-header-09. It is optional.
  *
  *   - The key is stored in the transaction that makes the change, so there is never one without
  *     the other.
  *   - A request that was refused changed nothing, so it isn't remembered: sent again, it is done
  *     then if it can be. That is our choice, the draft leaves it open.
  */
final class IdempotencyMiddleware(
    requestKeyRepository: RequestKeyRepository,
    userDatabase: UserDatabase
) {

  import IdempotencyMiddleware.{*, given}

  def once(routes: Routes[AccessTokenClaims, Response]): Routes[AccessTokenClaims, Response] =
    applyKeys(routes, accounting = false)

  def onceForAccounting(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] =
    applyKeys(routes, accounting = true)

  private def applyKeys(
      routes: Routes[AccessTokenClaims, Response],
      accounting: Boolean
  ): Routes[AccessTokenClaims, Response] = {
    val (posts, others) = routes.routes.partition(_.routePattern.method == Method.POST)
    val wrappedPosts    =
      if (posts.isEmpty) Routes.empty
      else
        UserRequests.intercept(Routes.fromIterable(posts))((user, request, work) =>
          requestKey(request).flatMap {
            case None      => work(request)
            case Some(key) => doOnce(user, key, request, work, accounting)
          }
        )
    if (others.isEmpty) wrappedPosts
    else Routes.fromIterable(others) ++ wrappedPosts
  }

  /**
    * For files: the key would be stored before the file is, so it could say "done" for a file that
    * never arrived. An error is better than a client that relies on it.
    */
  def refuseKeys(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] = {
    val (posts, others) = routes.routes.partition(_.routePattern.method == Method.POST)
    val wrappedPosts    =
      if (posts.isEmpty) Routes.empty
      else
        UserRequests.intercept(Routes.fromIterable(posts))((_, request, work) =>
          requestKey(request).flatMap {
            case None    => work(request)
            case Some(_) =>
              ZIO.fail(ApiError.BadRequest(s"$HeaderName can't be used for files").response)
          }
        )
    if (others.isEmpty) wrappedPosts
    else Routes.fromIterable(others) ++ wrappedPosts
  }

  private def doOnce(
      user: Subject,
      key: RequestKey,
      request: Request,
      work: Request => UserRequests.Work,
      accounting: Boolean
  ): UserRequests.Work =
    for {
      body <- request.body.asArray
                .orElseFail(ApiError.BadRequest("The body could not be read").response)
      hash      = hashOf(request, body)
      stored   <- requestKeyRepository.find(user, key)
      response <- stored match {
                    case Some(storedRequest) => repeated(storedRequest, hash)
                    case None                =>
                      val contentType = request.body.contentType
                      val readBody    = contentType.foldLeft(Body.fromArray(body))(_.contentType(_))
                      first(user, key, hash, accounting, work(request.copy(body = readBody)))
                  }
    } yield response

  private def first(
      user: Subject,
      key: RequestKey,
      hash: Array[Byte],
      accounting: Boolean,
      work: UserRequests.Work
  ): UserRequests.Work =
    for {
      now         <- Clock.instant
      isClaimed   <- Ref.make(false)
      keyedRequest = KeyedRequest(user, key, hash, now, isClaimed, accounting)
      // The answer is kept also when the client has just gone away: that is when it will ask again
      response <- ZIO
                    .uninterruptibleMask(restore =>
                      restore(userDatabase.withKey(keyedRequest)(work)).exit
                        .tap(exit => settle(user, key, exit).whenZIO(isClaimed.get))
                        .unexit
                    )
                    .catchSomeCause {
                      // Another request with the key was being done at the same moment, and this one was undone
                      case cause if cause.defects.contains(UserDatabase.KeyAlreadyUsed) =>
                        requestKeyRepository
                          .find(user, key)
                          .flatMap(_.fold(ZIO.fail(InProgress))(repeated(_, hash)))
                    }
    } yield response

  /**
    * After a change was made. What became of a request that failed by a mistake of ours or took too
    * long is not known, so its key stays without an answer.
    */
  private def settle(user: Subject, key: RequestKey, exit: Exit[Response, Response]): UIO[Unit] =
    (exit.foldExit(_.failureOption, Some(_)) match {
      case Some(response) if response.status.code < 400 =>
        response.body.asArray.orDie.flatMap(answer =>
          requestKeyRepository.saveAnswer(
            user,
            key,
            response.status.code,
            Option.when(answer.length <= MaxAnswerBytes)(answer)
          )
        )
      case Some(response) if response.status.code < 500 => requestKeyRepository.release(user, key)
      case _                                            => ZIO.unit
    })
      // The change was made, so the client gets its answer
      .catchAllCause(cause =>
        ZIO.logErrorCause("The answer to a request with a key not kept", cause)
      )

  private def repeated(storedRequest: StoredRequest, hash: Array[Byte]): IO[Response, Response] =
    if (!MessageDigest.isEqual(storedRequest.hash, hash)) ZIO.fail(OtherRequest)
    else
      (storedRequest.status, storedRequest.answer) match {
        case (None, _)                  => ZIO.fail(InProgress)
        case (Some(_), None)            => ZIO.fail(AnswerNotKept)
        case (Some(code), Some(answer)) =>
          ZIO.logInfo("A request that was sent again got its first answer") @@
            LogContext.details("status" -> code) *>
            ZIO.succeed(answerOf(code, answer))
      }

}

object IdempotencyMiddleware {

  // zio-http has none for its methods
  private given CanEqual[Method, Method] = CanEqual.derived

  private val HeaderName = "Idempotency-Key"

  // As long as the documentation says. Longer than any app goes on trying
  private val KeptFor  = 24.hours
  private val PageSize = 1000

  // The answer to one change is small. That of a large import is a list
  private val MaxAnswerBytes = 64 * 1024

  private val Malformed: Response =
    ApiError
      .BadRequest(
        s"$HeaderName must be one text in double quotes, with 1 to 255 characters of ASCII and without quotes in it"
      )
      .response

  // 422 as the draft says. The library has no error with this status
  private val OtherRequest: Response =
    ApiError
      .Conflict(s"This $HeaderName was used for another request")
      .response
      .copy(status = Status.UnprocessableEntity)

  private val InProgress: Response =
    ApiError
      .Conflict(
        s"A request with this $HeaderName has no answer yet. Try again in a moment; if that doesn't help, look whether the change was made"
      )
      .response

  private val AnswerNotKept: Response =
    ApiError.Conflict("This was done before, but its answer was too large to keep").response

  /**
    * The value is a String of RFC 9651 (section 3.3.3): in double quotes.
    */
  private def requestKey(request: Request): IO[Response, Option[RequestKey]] =
    request.headers.iterator
      .filter(_.headerName.equalsIgnoreCase(HeaderName))
      .map(_.renderedValue.trim)
      .toList match {
      case Nil         => ZIO.none
      case text :: Nil =>
        ZIO
          .fromOption(
            Option
              .when(text.length > 2 && text.startsWith("\"") && text.endsWith("\""))(
                text.substring(1, text.length - 1)
              )
              .flatMap(RequestKey.option(_))
          )
          .mapBoth(_ => Malformed, Some(_))
      case _ => ZIO.fail(Malformed)
    }

  /**
    * Of the address and the body. The length of the address stands before it, so that no part of
    * one can count as part of the other.
    */
  private def hashOf(request: Request, body: Array[Byte]): Array[Byte] = {
    val address = s"${request.method.name} ${request.url.encode}".getBytes(UTF_8)
    val digest  = MessageDigest.getInstance("SHA-256")
    digest.update(s"${address.length}:".getBytes(UTF_8))
    digest.update(address)
    digest.digest(body)
  }

  private def answerOf(code: Int, answer: Array[Byte]): Response = {
    val response = Response(Status.fromInt(code), body = Body.fromArray(answer))
      .addHeader(Header.CacheControl.NoStore)
    if (answer.isEmpty) response
    else response.addHeader(Header.ContentType(MediaType.application.json))
  }

  /**
    * Also removes the old keys, every hour. Several servers may do it at once.
    */
  val layer: URLayer[RequestKeyRepository & UserDatabase, IdempotencyMiddleware] =
    ZLayer.scoped(
      ZIO.fromFunctionZIO {
        (requestKeyRepository: RequestKeyRepository, userDatabase: UserDatabase) =>
          removeOld(requestKeyRepository)
            .catchAllCause(cause => ZIO.logErrorCause("Old request keys not removed", cause))
            .repeat(Schedule.spaced(1.hour).jittered)
            .forkScoped
            .as(IdempotencyMiddleware(requestKeyRepository, userDatabase))
      }
    )

  private[http] def removeOld(requestKeyRepository: RequestKeyRepository): UIO[Unit] =
    Clock.instant
      .flatMap(now => requestKeyRepository.removeBefore(now.minus(KeptFor), PageSize))
      .repeatWhile(_ == PageSize)
      .unit

}
