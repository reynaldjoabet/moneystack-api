package moneystack.http.notification

import zio.json.*

import moneystack.model.notification.*
import moneystack.model.text.Email
import moneystack.model.EnumCodec
import io.github.iltotore.iron.zioJson.given

given JsonCodec[NotificationKind] = EnumCodec(NotificationKind.render, NotificationKind.parse)

given JsonEncoder[Notification]             = DeriveJsonEncoder.gen[Notification]
given JsonCodec[NotificationPreference]     = DeriveJsonCodec.gen[NotificationPreference]
given JsonEncoder[EmailAddress]             = DeriveJsonEncoder.gen[EmailAddress]
given JsonEncoder[PushDevice]               = DeriveJsonEncoder.gen[PushDevice]
given JsonDecoder[NewPushSubscription.Keys] = DeriveJsonDecoder.gen[NewPushSubscription.Keys]
given JsonDecoder[NewPushSubscription]      = DeriveJsonDecoder.gen[NewPushSubscription]

final case class EmailBody(email: Email)
given JsonDecoder[EmailBody] = DeriveJsonDecoder.gen[EmailBody]

final case class EmailCodeBody(code: EmailCode)
given JsonDecoder[EmailCodeBody] = DeriveJsonDecoder.gen[EmailCodeBody]

/**
  * What `PushManager.subscribe` in a browser calls `applicationServerKey`.
  */
final case class PushKey(publicKey: VapidPublicKey)
given JsonEncoder[PushKey] = DeriveJsonEncoder.gen[PushKey]
