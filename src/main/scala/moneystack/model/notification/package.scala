package moneystack.model.notification

import java.util.UUID

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

type NotificationId = NotificationId.T
object NotificationId extends RefinedType[UUID, Pure] { given CanEqual[T, T] = CanEqual.derived }

type PushSubscriptionId = PushSubscriptionId.T
object PushSubscriptionId extends RefinedType[UUID, Pure] {

  given CanEqual[T, T] = CanEqual.derived
}

type DeliveryId = DeliveryId.T
object DeliveryId extends RefinedType[UUID, Pure] { given CanEqual[T, T] = CanEqual.derived }

/**
  * The code that is sent to an email address, to find out whether it is that of the user.
  */
type EmailCode = EmailCode.T
object EmailCode extends RefinedSubtype[String, Match["^[0-9]{8}$"]]

/**
  * A point on the curve P-256 as browsers write it: 65 bytes, the first of them 4, in base64url.
  */
private type UncompressedPoint = Match["^B[A-Za-z0-9_-]{86}$"]

/**
  * The key of a browser, which messages for it are encrypted with.
  */
type PushPublicKey = PushPublicKey.T
object PushPublicKey extends RefinedSubtype[String, UncompressedPoint]

/**
  * Our key, which browsers know us by (VAPID, RFC 8292).
  */
type VapidPublicKey = VapidPublicKey.T
object VapidPublicKey extends RefinedSubtype[String, UncompressedPoint]

/**
  * 16 bytes that only the browser and we know, in base64url.
  */
type PushAuthSecret = PushAuthSecret.T
object PushAuthSecret extends RefinedSubtype[String, Match["^[A-Za-z0-9_-]{22}$"]]

/**
  * Where to send the messages for a browser. Users choose this address and our worker calls it, so
  * it must be that of a push service of Apple, Google, Mozilla or Microsoft: with `https`, on the
  * usual port, and with a host in lower case letters, so that no two programs can read it in two
  * ways.
  */
type PushEndpointConstraint = Match[
  """^https://(fcm\.googleapis\.com|[a-z0-9-]{1,63}(\.[a-z0-9-]{1,63}){0,4}\.(push\.apple\.com|push\.services\.mozilla\.com|notify\.windows\.com))/[A-Za-z0-9._~!$&'()*+,;=:@%/?-]{1,1000}$"""
]

type PushEndpoint = PushEndpoint.T
object PushEndpoint extends RefinedSubtype[String, PushEndpointConstraint]
