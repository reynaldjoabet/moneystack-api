package moneystack.model.notification

/**
  * Which ways a user wants to hear of one kind of thing.
  */
final case class NotificationPreference(
    kind: NotificationKind,
    inApp: Boolean,
    email: Boolean,
    webPush: Boolean
) derives CanEqual {

  /**
    * A push message leads to its notification in the app, so it has to be there.
    */
  def consistent: NotificationPreference = copy(inApp = inApp || webPush)

}

object NotificationPreference {

  /**
    * For a kind that a user has not decided about.
    */
  def usual(notificationKind: NotificationKind): NotificationPreference =
    NotificationPreference(notificationKind, inApp = true, email = true, webPush = true)

}
