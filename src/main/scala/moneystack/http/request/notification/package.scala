package moneystack.http.request.notification

import zio.json.*

import moneystack.http.request.RequestDecoder
import io.github.iltotore.iron.jsoniter.given
import moneystack.model.notification.*
import moneystack.model.JsonCodecs.keyed
import io.github.iltotore.iron.zioJson.given

given RequestDecoder[UpdateNotificationPreferenceRequest] =
  RequestDecoder.derived[UpdateNotificationPreferenceRequest]

given JsonDecoder[PushSubscriptionKeys] = DeriveJsonDecoder.gen[PushSubscriptionKeys]

given RequestDecoder[CreatePushSubscriptionRequest] =
  RequestDecoder.derived[CreatePushSubscriptionRequest]

given RequestDecoder[SetEmailRequest] = RequestDecoder.derived[SetEmailRequest]

given RequestDecoder[VerifyEmailRequest] = RequestDecoder.derived[VerifyEmailRequest]
