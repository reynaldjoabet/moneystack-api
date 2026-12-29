package moneystack.model.notification

import moneystack.model.Title

/**
  * What a browser gives a page that may show notifications, as in the JSON of its
  * `PushSubscription`.
  */
final case class NewPushSubscription(
    endpoint: PushEndpoint,
    keys: PushSubscriptionKeys,
    label: Option[Title]
)
