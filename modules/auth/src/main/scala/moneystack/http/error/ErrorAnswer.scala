package moneystack.http.error

import zio.http.{Body, Header, MediaType, Response, Status}
import zio.json.*

import moneystack.model.error.{ErrorCode, ErrorDescription, ErrorResponse}

/**
  * The HTTP answer for a refused request, with the same JSON for all errors.
  */
object ErrorAnswer {

  def apply(status: Status, document: ErrorResponse): Response = {
    val refusal = Response(status = status, body = Body.fromString(document.toJson))
      .addHeader(Header.ContentType(MediaType.application.json))
      .addHeader(Header.CacheControl.NoStore)
    if (status.code == 503) refusal.addHeader("Retry-After", "1") else refusal
  }

  /**
    * For a 503, whatever cannot be reached or is too busy.
    */
  val Unavailable: ErrorResponse =
    ErrorResponse(
      ErrorCode("temporarily_unavailable"),
      Some(ErrorDescription("Try again in a moment"))
    )

}
