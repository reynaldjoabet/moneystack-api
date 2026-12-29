package moneystack.model.notification

import java.time.Instant
import java.util.UUID

/**
  * @param subjectId
  *   what it is about: the recurring transaction, the account, the price alert or the bank
  *   connection. It can be gone already
  */
final case class Notification(
    id: NotificationId,
    kind: NotificationKind,
    title: String,
    body: Option[String],
    subjectId: Option[UUID],
    createdAt: Instant,
    readAt: Option[Instant]
)
