package moneystack.http.error

import zio.http.{Response, Status}

import moneystack.model.error.{ErrorCode, ErrorDescription, ErrorResponse}

/**
  * Every way in which this API refuses a request, apart from what is wrong with a token or proof,
  * which is an `AuthError`.
  */
enum ApiError derives CanEqual {

  /**
    * As many requests as allowed are being worked on.
    */
  case Busy
  case TookTooLong

  /**
    * The headers together are longer than any token and proof need.
    */
  case HeadersTooLarge
  case NotFound

  // What the features refuse. The problem is for the developer of the client, and says nothing about data of others

  case Invalid(problem: String)
  case Forbidden(problem: String)

  /**
    * Something that the request names is not there, or belongs to somebody else: the answer is the
    * same, so that nobody finds out what others have.
    */
  case Missing(problem: String)

  /**
    * The request is right, but not for how things are now.
    */
  case Conflict(problem: String)

  /**
    * A mistake of ours. The cause is only in the logs.
    */
  case Internal

}

object ApiError {

  extension (error: ApiError) {

    def status: Status = error match {
      case Busy            => Status.ServiceUnavailable
      case TookTooLong     => Status.ServiceUnavailable
      case HeadersTooLarge => Status.RequestHeaderFieldsTooLarge
      case NotFound        => Status.NotFound
      case Invalid(_)      => Status.BadRequest
      case Forbidden(_)    => Status.Forbidden
      case Missing(_)      => Status.NotFound
      case Conflict(_)     => Status.Conflict
      case Internal        => Status.InternalServerError
    }

    def response: Response = ErrorAnswer(error.status, error.document)

    private def document: ErrorResponse = error match {
      case Busy | TookTooLong => ErrorAnswer.Unavailable
      case HeadersTooLarge    =>
        ErrorResponse(ErrorCode.InvalidRequest, Some(ErrorDescription("The headers are too large")))
      case NotFound =>
        ErrorResponse(ErrorCode("not_found"), Some(ErrorDescription("There is nothing here")))
      case Invalid(problem)   => ErrorResponse(ErrorCode.InvalidRequest, describe(problem))
      case Forbidden(problem) => ErrorResponse(ErrorCode("forbidden"), describe(problem))
      case Missing(problem)   => ErrorResponse(ErrorCode("not_found"), describe(problem))
      case Conflict(problem)  => ErrorResponse(ErrorCode("conflict"), describe(problem))
      case Internal           =>
        ErrorResponse(ErrorCode("internal_error"), Some(ErrorDescription("The request failed")))
    }

  }

  // Enough for a list of what is wrong in a file, and not for a whole file
  private val MaxDescriptionChars = 2000

  /**
    * The problem can quote the request, so characters that a description may not have are replaced.
    */
  private def describe(problem: String): Option[ErrorDescription] =
    ErrorDescription.option(
      problem
        .take(MaxDescriptionChars)
        .map(char => if (char < ' ' || char > '~' || char == '\\') '?' else char)
        .replace('"', '\'')
    )

}
