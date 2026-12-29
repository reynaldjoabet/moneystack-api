package moneystack.client.webpush

import java.math.BigInteger
import java.security.{KeyFactory, Signature}
import java.security.interfaces.ECPrivateKey
import java.security.spec.ECPrivateKeySpec
import java.time.Instant
import java.util.Date

import moneystack.model.notification.VapidPublicKey
import com.nimbusds.jose.{JOSEObjectType, JWSAlgorithm, JWSHeader}
import com.nimbusds.jose.crypto.ECDSASigner
import com.nimbusds.jose.jwk.Curve
import com.nimbusds.jwt.{JWTClaimsSet, SignedJWT}

/**
  * The pair of keys that push services know us by (VAPID, RFC 8292). Doesn't print the private one.
  */
final class VapidKeys private (
    val publicKey: VapidPublicKey,
    privateKey: ECPrivateKey,
    contact: String
) {

  import VapidKeys.*

  /**
    * The `Authorization` header for a push service.
    *
    * @param origin
    *   of the service, such as `https://fcm.googleapis.com`: it can't use the token elsewhere
    */
  def authorization(origin: String, now: Instant): String = {
    val token = SignedJWT(
      JWSHeader.Builder(JWSAlgorithm.ES256).`type`(JOSEObjectType.JWT).build,
      JWTClaimsSet
        .Builder()
        .audience(origin)
        .expirationTime(Date.from(now.plusSeconds(TokenSeconds)))
        .subject(contact)
        .build
    )
    token.sign(ECDSASigner(privateKey, Curve.P_256))
    s"vapid t=${token.serialize}, k=$publicKey"
  }

  override def toString: String = s"VapidKeys($publicKey)"

}

object VapidKeys {

  // At most 24 hours (RFC 8292 section 2). Less, because clocks differ
  private val TokenSeconds = 12L * 60 * 60

  /**
    * @param privateKey
    *   32 bytes in base64url, as the usual tools print it
    * @param contact
    *   a `mailto:` or `https:` address, where a push service can reach whoever runs this
    */
  def either(
      publicKey: VapidPublicKey,
      privateKey: String,
      contact: String
  ): Either[String, VapidKeys] =
    if (!PrivateKeyText.matches(privateKey)) Left("Should be 32 bytes in base64url")
    else
      try {
        val point      = WebPushEncryption.publicKey(WebPushEncryption.decode(publicKey))
        val signingKey = KeyFactory
          .getInstance("EC")
          .generatePrivate(
            ECPrivateKeySpec(
              BigInteger(1, WebPushEncryption.decode(privateKey)),
              point.getParams
            )
          )
          .asInstanceOf[ECPrivateKey]
        val signer = Signature.getInstance("SHA256withECDSA")
        signer.initSign(signingKey)
        signer.update(privateKey.length.toByte)
        val signature = signer.sign()
        signer.initVerify(point)
        signer.update(privateKey.length.toByte)
        Either.cond(
          signer.verify(signature),
          VapidKeys(publicKey, signingKey, contact),
          "Should belong to the public key"
        )
      } catch {
        case _: java.security.GeneralSecurityException => Left("Should belong to the public key")
      }

  private val PrivateKeyText = "^[A-Za-z0-9_-]{43}$".r

}
