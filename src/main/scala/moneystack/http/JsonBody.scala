package moneystack.http

import zio.*
import zio.http.{Body, Header, Headers, MediaType, Request, Response, Status}
import zio.json.*
import zio.json.ast.Json

import moneystack.model.InputLimits
import resourceserver.http.error.ApiError
import resourceserver.model.JsonReader

/**
  * The JSON that the features read and answer.
  */
object JsonBody {

  def respond[A: JsonEncoder](status: Status, document: A): Response =
    Response(
      status,
      Headers(Header.ContentType(MediaType.application.json)),
      Body.fromString(document.toJson)
    )

  def ok[A: JsonEncoder](document: A): Response = respond(Status.Ok, document)

  def created[A: JsonEncoder](document: A): Response = respond(Status.Created, document)

  /**
    * Adds the fields of a second document to those of the first, for values that a class calculates
    * and does not hold.
    */
  def withFields[A, B](own: JsonEncoder[A], extra: A => B)(using
      extraFields: JsonEncoder[B]
  ): JsonEncoder[A] =
    JsonEncoder[Json].contramap { document =>
      val added = extraFields.toJsonAST(extra(document))
      own.toJsonAST(document).flatMap(fields => added.map(fields.merge)).getOrElse(Json.Null)
    }

  /**
    * The body of the request. One that is not the right JSON is refused, with the name of the wrong
    * field, and so are values outside of [[InputLimits]].
    */
  def read[A: JsonDecoder](request: Request): IO[Response, A] =
    request.body.asArray
      .mapError(_ => ApiError.BadRequest("The body could not be read").response)
      .flatMap(body =>
        ZIO
          .fromEither(
            JsonReader
              .readTree(body)
              .flatMap(InputLimits.document)
              .flatMap(_ => JsonReader.read[A](body))
          )
          .mapError(ApiError.BadRequest(_).response)
      )

}
