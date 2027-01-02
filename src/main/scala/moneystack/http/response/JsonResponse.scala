package moneystack.http.response

import zio.http.{Body, Header, Headers, MediaType, Response, Status}

import com.github.plokhotnyuk.jsoniter_scala.core.writeToArray

/**
  * Makes the HTTP answers that have JSON in them.
  */
object JsonResponse {

  def withStatus[A: ResponseEncoder](status: Status, document: A): Response =
    Response(
      status,
      Headers(Header.ContentType(MediaType.application.json)),
      Body.fromArray(writeToArray(document))
    )

  def ok[A: ResponseEncoder](document: A): Response = withStatus(Status.Ok, document)

  def created[A: ResponseEncoder](document: A): Response = withStatus(Status.Created, document)

}
