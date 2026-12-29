package moneystack.model.notification

import moneystack.model.KeyedEnum

enum NotificationChannel(val key: String) derives CanEqual {

  case Email   extends NotificationChannel("email")
  case WebPush extends NotificationChannel("web_push")

}

object NotificationChannel extends KeyedEnum[NotificationChannel] {
  def key(a: NotificationChannel) = a.key
}
