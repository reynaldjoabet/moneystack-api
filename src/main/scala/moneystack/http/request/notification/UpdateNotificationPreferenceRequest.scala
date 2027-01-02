package moneystack.http.request.notification

import moneystack.model.notification.{NotificationKind, NotificationPreference}

final case class UpdateNotificationPreferenceRequest(
    kind: NotificationKind,
    inApp: Boolean,
    email: Boolean,
    webPush: Boolean
) {

  def toNotificationPreference: NotificationPreference =
    NotificationPreference(kind, inApp, email, webPush)

}
