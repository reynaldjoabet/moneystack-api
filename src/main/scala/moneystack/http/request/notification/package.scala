package moneystack.http.request.notification

import zio.json.*

import moneystack.model.notification.*
import io.github.iltotore.iron.zioJson.given

given JsonDecoder[NotificationPreference] = DeriveJsonDecoder.gen[NotificationPreference]

given JsonDecoder[PushSubscriptionKeys] = DeriveJsonDecoder.gen[PushSubscriptionKeys]

given JsonDecoder[NewPushSubscription] = DeriveJsonDecoder.gen[NewPushSubscription]

given JsonDecoder[EmailBody] = DeriveJsonDecoder.gen[EmailBody]

given JsonDecoder[EmailCodeBody] = DeriveJsonDecoder.gen[EmailCodeBody]
