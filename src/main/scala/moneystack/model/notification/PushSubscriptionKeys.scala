package moneystack.model.notification

final case class PushSubscriptionKeys(p256dh: PushPublicKey, auth: PushAuthSecret)
