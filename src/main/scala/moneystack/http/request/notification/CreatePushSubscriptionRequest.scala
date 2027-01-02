package moneystack.http.request.notification

import moneystack.model.notification.{NewPushSubscription, PushEndpoint, PushSubscriptionKeys}
import moneystack.model.Title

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
