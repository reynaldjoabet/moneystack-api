package moneystack.http.request.notification

import zio.json.*

import moneystack.http.request.RequestDecoder
import io.github.iltotore.iron.jsoniter.given
import moneystack.model.notification.*
import moneystack.model.JsonCodecs.keyed
import io.github.iltotore.iron.zioJson.given

given RequestDecoder[NotificationPreference] = RequestDecoder.derived[NotificationPreference]

given JsonDecoder[PushSubscriptionKeys] = DeriveJsonDecoder.gen[PushSubscriptionKeys]

given RequestDecoder[NewPushSubscription] = RequestDecoder.derived[NewPushSubscription]

given RequestDecoder[EmailBody] = RequestDecoder.derived[EmailBody]

given RequestDecoder[EmailCodeBody] = RequestDecoder.derived[EmailCodeBody]
