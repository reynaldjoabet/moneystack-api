package moneystack.model.notification

import java.time.Instant

import moneystack.model.Title

/**
  * A browser of a user, without what is needed to send to it.
  */
final case class PushDevice(id: PushSubscriptionId, label: Title, createdAt: Instant)
