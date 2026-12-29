package moneystack.model.notification

import java.util.UUID

/**
  * What has to be sent, reserved for one worker.
  *
  * @param attempts
  *   how many tries there were with this one. The result only counts while no other worker has
  *   taken it
  */
final case class DueDelivery(
    id: DeliveryId,
    attempts: Int,
    notificationId: NotificationId,
    kind: NotificationKind,
    title: String,
    body: Option[String],
    subjectId: Option[UUID],
    target: DeliveryTarget
)
