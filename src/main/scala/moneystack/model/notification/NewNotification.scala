package moneystack.model.notification

import java.util.UUID

import resourceserver.model.jose.Subject

/**
  * What to tell a user, unless they don't want to know.
  *
  * @param title
  *   can reach somebody by email, so it never has text that another user wrote
  * @param deduplicationKey
  *   the same one is told to a user only once
  */
final case class NewNotification(
    userId: Subject,
    kind: NotificationKind,
    title: String,
    body: Option[String],
    subjectId: Option[UUID],
    deduplicationKey: String
)
