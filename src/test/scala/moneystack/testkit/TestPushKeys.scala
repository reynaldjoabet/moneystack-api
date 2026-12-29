package moneystack.testkit

import java.util.UUID

import moneystack.client.webpush.VapidKeys
import moneystack.model.notification.*

/**
  * The keys of the example in RFC 8291 section 5: public, so for tests only.
  */
object TestPushKeys {

  val vapidPublicKey: VapidPublicKey = VapidPublicKey(
    "BP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27mlmlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A8"
  )

  val vapidPrivateKey: String = "yfWPiYE-n46HLnH0KqZOF1fJJU3MYrct3AELtAQ-oRw"

  val vapidKeys: VapidKeys = VapidKeys
    .either(vapidPublicKey, vapidPrivateKey, "mailto:a@example.com")
    .fold(problem => throw IllegalStateException(problem), identity)

  val browserKey: PushPublicKey = PushPublicKey(
    "BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4"
  )

  val authSecret: PushAuthSecret = PushAuthSecret("BTBZMqHH6r4Tts7J_aSIgg")

  /**
    * @param endpoint
    *   not checked, because tests send to their own computer
    */
  def pushTarget(endpoint: String): PushTarget =
    PushTarget(
      PushSubscriptionId(UUID.randomUUID()),
      PushEndpoint.assume(endpoint),
      browserKey,
      authSecret
    )

}
