package moneystack.client.webpush

import java.math.BigInteger
import java.security.{KeyFactory, KeyPair}
import java.security.interfaces.ECPrivateKey
import java.security.spec.ECPrivateKeySpec
import java.time.Instant
import java.util.{Base64, UUID}

import moneystack.model.notification.*
import com.nimbusds.jose.crypto.ECDSAVerifier
import com.nimbusds.jwt.SignedJWT
import munit.FunSuite

/**
  * With the example in RFC 8291 section 5.
  */
class WebPushSuite extends FunSuite {

  private val browserKey = PushPublicKey(
    "BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4"
  )

  private val senderKey = VapidPublicKey(
    "BP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27mlmlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A8"
  )

  private val senderPrivateKey = "yfWPiYE-n46HLnH0KqZOF1fJJU3MYrct3AELtAQ-oRw"

  private val pushTarget = PushTarget(
    PushSubscriptionId(UUID.randomUUID()),
    PushEndpoint("https://fcm.googleapis.com/fcm/send/abc"),
    browserKey,
    PushAuthSecret("BTBZMqHH6r4Tts7J_aSIgg")
  )

  private def base64url(bytes: Array[Byte]) =
    Base64.getUrlEncoder.withoutPadding.encodeToString(bytes)

  test("encrypts the example of the RFC as the RFC does") {
    val point      = WebPushEncryption.publicKey(WebPushEncryption.decode(senderKey))
    val privateKey = KeyFactory
      .getInstance("EC")
      .generatePrivate(
        ECPrivateKeySpec(
          BigInteger(1, WebPushEncryption.decode(senderPrivateKey)),
          point.getParams
        )
      )
      .asInstanceOf[ECPrivateKey]
    val body = WebPushEncryption.encryptWith(
      "When I grow up, I want to be a watermelon".getBytes,
      pushTarget,
      KeyPair(point, privateKey),
      WebPushEncryption.decode("DGv6ra1nlYgDCS1FRnbzlw")
    )
    assertEquals(
      base64url(body),
      "DGv6ra1nlYgDCS1FRnbzlwAAEABBBP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27ml" +
        "mlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A_yl95bQpu6cVPT" +
        "pK4Mqgkf1CXztLVBSt2Ks3oZwbuwXPXLWyouBWLVWGNWQexSgSxsj_Qulcy4a-fN"
    )
  }

  test("uses another key and another salt for each message") {
    val bodies = List.fill(20)(WebPushEncryption.encrypt(Array[Byte](1), pushTarget))
    assertEquals(bodies.map(body => base64url(body.take(16))).distinct.size, 20)
    assertEquals(bodies.map(body => base64url(body.slice(21, 86))).distinct.size, 20)
  }

  test("a key that is not on the curve is refused, as it could give away the secret") {
    val offCurve = PushPublicKey.assume("B" + "A" * 85 + "E")
    val _        = intercept[Exception](
      WebPushEncryption.encrypt(Array[Byte](1), pushTarget.copy(publicKey = offCurve))
    )
  }

  test("signs for one push service and half a day, and never prints the private key") {
    val vapidKeys = VapidKeys
      .either(senderKey, senderPrivateKey, "mailto:a@example.com")
      .fold(fail(_), identity)
    val now    = Instant.parse("2026-06-15T12:00:00Z")
    val header = vapidKeys.authorization("https://fcm.googleapis.com", now)
    header match {
      case s"vapid t=$token, k=$key" =>
        val signed = SignedJWT.parse(token)
        assertEquals(key, senderKey: String)
        assert(
          signed.verify(ECDSAVerifier(WebPushEncryption.publicKey(WebPushEncryption.decode(key))))
        )
        val claims = signed.getJWTClaimsSet
        assertEquals(claims.getAudience.get(0), "https://fcm.googleapis.com")
        assertEquals(claims.getSubject, "mailto:a@example.com")
        assertEquals(claims.getExpirationTime.toInstant, now.plusSeconds(43200))
      case _ => fail(header)
    }
    assert(!vapidKeys.toString.contains(senderPrivateKey))
  }

  test("refuses a private key of another pair, and what is none") {
    List("q1dXpw3UpT5VOmu_cf_v6ih07Aems3njxI-JWgLcM94", "A" * 43, "short", "").foreach(text =>
      assert(VapidKeys.either(senderKey, text, "mailto:a@example.com").isLeft, text)
    )
  }

  test("only the push services of the browsers can be called") {
    List(
      "https://fcm.googleapis.com/fcm/send/a:b",
      "https://web.push.apple.com/Qabc",
      "https://updates.push.services.mozilla.com/wpush/v2/gAA",
      "https://wns2-am3p.notify.windows.com/w/?token=BQ%3d"
    ).foreach(url => assert(PushEndpoint.either(url).isRight, url))
    List(
      "http://fcm.googleapis.com/a",
      "https://fcm.googleapis.com:8443/a",
      "https://fcm.googleapis.com@evil.example/a",
      "https://evil.example/fcm.googleapis.com/",
      "https://fcm.googleapis.com.evil.example/a",
      "https://evilfcm.googleapis.com/a",
      "https://evilpush.apple.com/a",
      "https://push.apple.com/a",
      "https://a.push.apple.com\\@evil.example/a",
      "https://a.push.apple.com/a#b",
      "https://a.push.apple.com/a\r\nHost: b",
      "https://169.254.169.254/latest",
      "https://localhost/a",
      "https://FCM.googleapis.com/a",
      ""
    ).foreach(url => assert(PushEndpoint.either(url).isLeft, url))
  }

}
