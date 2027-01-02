package moneystack.http.request

import zio.*
import zio.http.{Request, Response}

import resourceserver.http.error.ApiError

/**
  * Reads the JSON that a caller sends in the body of a request.
  */
object JsonBodyReader {

  /**
    * One that is not the right JSON is refused, with the name of the wrong field, and so are values
    * outside of the input limits.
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
