package moneystack.http.error

import moneystack.model.error.NotificationError
import resourceserver.http.error.ApiError

/**
  * How the notification routes answer an error.
  */
object NotificationApiError {

  /**
    * No `case _`: a new error does not compile until it has an answer.
    */
  def of(notificationError: NotificationError): ApiError = {
    import NotificationError.*
    notificationError match {
      case NotificationNotFound(_) | PushSubscriptionNotFound(_) =>
        ApiError.NotFound(notificationError.toString)
      case WebPushUnavailable       => ApiError.Conflict("Push messages are not set up")
      case TooManyPushSubscriptions => ApiError.Conflict("Too many browsers. Remove one first")
      case TooManyEmailCodes        =>
        ApiError.Conflict("One code a minute, and 5 a day. Try again later")
      case WrongEmailCode =>
        ApiError.BadRequest("The code is wrong, too old or was tried too often")
    }
  }

}
