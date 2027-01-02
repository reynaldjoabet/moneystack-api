package moneystack.http.response.notification

import moneystack.http.response.ResponseEncoder
import moneystack.http.response.ResponseEncoder.keyed
import moneystack.model.notification.*
import io.github.iltotore.iron.jsoniter.given

given ResponseEncoder[Notification] = ResponseEncoder.derived[Notification]

given ResponseEncoder[NotificationPreference] = ResponseEncoder.derived[NotificationPreference]

given ResponseEncoder[EmailAddress] = ResponseEncoder.derived[EmailAddress]

given ResponseEncoder[PushDevice] = ResponseEncoder.derived[PushDevice]

given ResponseEncoder[PushKeyResponse] = ResponseEncoder.derived[PushKeyResponse]
