package moneystack.http.request.notification

import moneystack.model.notification.{NewPushSubscription, PushEndpoint, PushSubscriptionKeys}
import moneystack.model.Title

/**
  * What a browser gives a page that may show notifications, as in the JSON of its
  * `PushSubscription`.
  */
final case class CreatePushSubscriptionRequest(
    endpoint: PushEndpoint,
    keys: PushSubscriptionKeys,
    label: Option[Title]
) {

  def newPushSubscription: NewPushSubscription = NewPushSubscription(
    endpoint = endpoint,
    keys = keys,
    label = label
  )

}
