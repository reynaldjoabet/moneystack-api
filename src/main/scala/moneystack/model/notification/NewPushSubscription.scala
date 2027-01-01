package moneystack.model.notification

import moneystack.model.Title

/**
  * A browser that a user wants push messages on, before it has an id.
  */
final case class NewPushSubscription(
    endpoint: PushEndpoint,
    keys: PushSubscriptionKeys,
    label: Option[Title]
)
