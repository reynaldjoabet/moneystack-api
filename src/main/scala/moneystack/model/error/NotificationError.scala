package moneystack.model.error

import moneystack.model.notification.*

enum NotificationError derives CanEqual {

  case NotificationNotFound(id: NotificationId)
  case PushSubscriptionNotFound(id: PushSubscriptionId)

  /**
    * The server has no key to sign push messages with.
    */
  case WebPushUnavailable
  case TooManyPushSubscriptions
  case TooManyEmailCodes

  /**
    * Also when it is too old or was tried too often.
    */
  case WrongEmailCode

}
