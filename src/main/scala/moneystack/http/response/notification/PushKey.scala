package moneystack.http.response.notification

import moneystack.model.notification.*

/**
  * What `PushManager.subscribe` in a browser calls `applicationServerKey`.
  */
final case class PushKey(publicKey: VapidPublicKey)
