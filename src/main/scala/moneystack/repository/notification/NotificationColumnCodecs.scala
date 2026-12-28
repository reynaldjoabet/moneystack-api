package moneystack.repository.notification

import moneystack.model.notification.*
import moneystack.repository.ColumnCodecs
import com.augustnagro.magnum.DbCodec

/**
  * Magnum codecs for the tables of the notifications.
  */
object NotificationColumnCodecs {

  export ColumnCodecs.given
  export com.augustnagro.magnum.pg.PgCodec.given

  given notificationId: DbCodec[NotificationId] =
    ColumnCodecs.uuidOf(NotificationId.assume, _.value)

  given pushSubscriptionId: DbCodec[PushSubscriptionId] =
    ColumnCodecs.uuidOf(PushSubscriptionId.assume, _.value)

  given deliveryId: DbCodec[DeliveryId] = ColumnCodecs.uuidOf(DeliveryId.assume, _.value)

  given emailCode: DbCodec[EmailCode] =
    ColumnCodecs.checked(DbCodec[String], EmailCode.either, identity)

  given pushPublicKey: DbCodec[PushPublicKey] =
    ColumnCodecs.checked(DbCodec[String], PushPublicKey.either, identity)

  given vapidPublicKey: DbCodec[VapidPublicKey] =
    ColumnCodecs.checked(DbCodec[String], VapidPublicKey.either, identity)

  given pushAuthSecret: DbCodec[PushAuthSecret] =
    ColumnCodecs.checked(DbCodec[String], PushAuthSecret.either, identity)

  given pushEndpoint: DbCodec[PushEndpoint] =
    ColumnCodecs.checked(DbCodec[String], PushEndpoint.either, identity)

  given notificationKind: DbCodec[NotificationKind] =
    ColumnCodecs.enumOf(NotificationKind.parse, NotificationKind.render)

  given notificationChannel: DbCodec[NotificationChannel] =
    ColumnCodecs.enumOf(NotificationChannel.parse, NotificationChannel.render)

  given notification: DbCodec[Notification]                     = DbCodec.derived
  given notificationPreference: DbCodec[NotificationPreference] = DbCodec.derived
  given pushDevice: DbCodec[PushDevice]                         = DbCodec.derived
  given dueEmailCode: DbCodec[DueEmailCode]                     = DbCodec.derived

}
