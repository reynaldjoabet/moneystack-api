package moneystack.http.response.notification

import zio.json.*

import moneystack.model.notification.*
import io.github.iltotore.iron.zioJson.given

given JsonEncoder[Notification] = DeriveJsonEncoder.gen[Notification]

given JsonEncoder[NotificationPreference] = DeriveJsonEncoder.gen[NotificationPreference]

given JsonEncoder[EmailAddress] = DeriveJsonEncoder.gen[EmailAddress]

given JsonEncoder[PushDevice] = DeriveJsonEncoder.gen[PushDevice]

given JsonEncoder[PushKey] = DeriveJsonEncoder.gen[PushKey]
