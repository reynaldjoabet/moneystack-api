package moneystack.http

import zio.*
import zio.http.{Body, Header, Headers, MediaType, Request, Response, Status}

import moneystack.http.request.RequestDecoder
import moneystack.http.response.ResponseEncoder
import com.github.plokhotnyuk.jsoniter_scala.core.writeToArray
import resourceserver.http.error.ApiError

/**
  * The JSON that the features read and answer.
  */
object JsonBody {

  def respond[A: ResponseEncoder](status: Status, document: A): Response =
    Response(
      status,
      Headers(Header.ContentType(MediaType.application.json)),
      Body.fromArray(writeToArray(document))
    )

  def ok[A: ResponseEncoder](document: A): Response = respond(Status.Ok, document)

  def created[A: ResponseEncoder](document: A): Response = respond(Status.Created, document)

  /**
    * The body of the request. One that is not the right JSON is refused, with the name of the wrong
    * field, and so are values outside of the input limits.
    */
  def read[A: RequestDecoder](request: Request): IO[Response, A] =
    request.body.asArray
      .mapError(_ => ApiError.BadRequest("The body could not be read").response)
      .flatMap(body =>
        ZIO
          .fromEither(summon[RequestDecoder[A]].read(body))
          .mapError(ApiError.BadRequest(_).response)
      )

}
