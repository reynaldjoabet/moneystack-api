package moneystack.model.notification

import moneystack.model.Email

enum DeliveryTarget {

  case ByEmail(email: Email)
  case ByWebPush(pushTarget: PushTarget)

}
