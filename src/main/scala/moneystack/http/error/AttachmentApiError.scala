package moneystack.http.error

import moneystack.model.error.AttachmentError
import resourceserver.http.error.ApiError

/**
  * How the routes for files answer an error.
  */
object AttachmentApiError {

  /**
    * No `case _`: a new error does not compile until it has an answer.
    */
  def of(attachmentError: AttachmentError): ApiError = {
    import AttachmentError.*
    attachmentError match {
      case AttachmentNotFound(_) | TransactionNotFound(_) =>
        ApiError.NotFound(attachmentError.toString)
      case WrongMediaType     => ApiError.BadRequest("Only JPEG, PNG, WebP and PDF files")
      case TooLarge           => ApiError.BodyTooLarge
      case TooManyAttachments =>
        ApiError.Conflict("At most 10 files for a transaction, and 1 GB for a user")
      case NotSetUp           => ApiError.Conflict("Files are not set up")
      case StorageUnavailable => ApiError.TimedOut
    }
  }

}
