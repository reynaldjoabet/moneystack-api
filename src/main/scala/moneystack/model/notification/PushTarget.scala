package moneystack.model.notification

final case class PushTarget(
    id: PushSubscriptionId,
    endpoint: PushEndpoint,
    publicKey: PushPublicKey,
    authSecret: PushAuthSecret
)
