package moneystack.repository.codecs.notification

import moneystack.model.notification.*
import moneystack.repository.codecs.{checked, enumOf, uuidOf, given}
import com.augustnagro.magnum.DbCodec

// Magnum codecs for the tables of the notifications.

given notificationId: DbCodec[NotificationId] =
  uuidOf(NotificationId.assume, _.value)

given pushSubscriptionId: DbCodec[PushSubscriptionId] =
  uuidOf(PushSubscriptionId.assume, _.value)

given deliveryId: DbCodec[DeliveryId] = uuidOf(DeliveryId.assume, _.value)

given emailCode: DbCodec[EmailCode] =
  checked(DbCodec[String], EmailCode.either, identity)

given pushPublicKey: DbCodec[PushPublicKey] =
  checked(DbCodec[String], PushPublicKey.either, identity)

given vapidPublicKey: DbCodec[VapidPublicKey] =
  checked(DbCodec[String], VapidPublicKey.either, identity)

given pushAuthSecret: DbCodec[PushAuthSecret] =
  checked(DbCodec[String], PushAuthSecret.either, identity)

given pushEndpoint: DbCodec[PushEndpoint] =
  checked(DbCodec[String], PushEndpoint.either, identity)

given notificationKind: DbCodec[NotificationKind] =
  enumOf(NotificationKind.parse, NotificationKind.render)

given notificationChannel: DbCodec[NotificationChannel] =
  enumOf(NotificationChannel.parse, NotificationChannel.render)

given notification: DbCodec[Notification]                     = DbCodec.derived
given notificationPreference: DbCodec[NotificationPreference] = DbCodec.derived
given pushDevice: DbCodec[PushDevice]                         = DbCodec.derived
given dueEmailCode: DbCodec[DueEmailCode]                     = DbCodec.derived
given pushTarget: DbCodec[PushTarget]                         = DbCodec.derived
