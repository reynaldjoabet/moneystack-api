package moneystack.client.webpush

import java.math.BigInteger
import java.nio.charset.StandardCharsets.US_ASCII
import java.nio.ByteBuffer
import java.security.{AlgorithmParameters, KeyFactory, KeyPair, KeyPairGenerator, SecureRandom}
import java.security.interfaces.ECPublicKey
import java.security.spec.{ECGenParameterSpec, ECParameterSpec, ECPoint, ECPublicKeySpec}
import java.util.Base64

import moneystack.model.notification.PushTarget
import javax.crypto.{Cipher, KeyAgreement, Mac}
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}

/**
  * Encrypts a message so that only one browser can read it, and not the push service in between
  * (RFC 8291). The names of the values are those of its section 3.4.
  */
object WebPushEncryption {

  /**
    * The longest message that every push service takes (RFC 8291 section 4).
    */
  val MaxMessageBytes = 3993

  private val RecordSize = 4096
  private val SaltBytes  = 16
  private val PointBytes = 65

  // The end of the last record (RFC 8188 section 2)
  private val LastRecord: Byte = 2

  private val secureRandom = SecureRandom()

  private val p256: ECParameterSpec = {
    val parameters = AlgorithmParameters.getInstance("EC")
    parameters.init(ECGenParameterSpec("secp256r1"))
    parameters.getParameterSpec(classOf[ECParameterSpec])
  }

  /**
    * The body of a request with `Content-Encoding: aes128gcm`. Throws when the key of the browser
    * is not a point on the curve.
    */
  def encrypt(message: Array[Byte], pushTarget: PushTarget): Array[Byte] = {
    val salt = new Array[Byte](SaltBytes)
    secureRandom.nextBytes(salt)
    // A new pair for each message, and never the one that signs (RFC 8292 section 3.2)
    val generator = KeyPairGenerator.getInstance("EC")
    generator.initialize(ECGenParameterSpec("secp256r1"), secureRandom)
    encryptWith(message, pushTarget, generator.generateKeyPair().nn, salt)
  }

  private[webpush] def encryptWith(
      message: Array[Byte],
      pushTarget: PushTarget,
      senderKeys: KeyPair,
      salt: Array[Byte]
  ): Array[Byte] = {
    val uaPublic  = decode(pushTarget.publicKey)
    val asPublic  = pointOf(senderKeys.getPublic.asInstanceOf[ECPublicKey])
    val agreement = KeyAgreement.getInstance("ECDH")
    agreement.init(senderKeys.getPrivate)
    val _          = agreement.doPhase(publicKey(uaPublic), true)
    val ecdhSecret = agreement.generateSecret()
    val prkKey     = hmacSHA256(decode(pushTarget.authSecret), ecdhSecret)
    val keyInfo    = ascii("WebPush: info") ++ Array[Byte](0) ++ uaPublic ++ asPublic
    val ikm        = hmacSHA256(prkKey, keyInfo ++ Array[Byte](1))
    val prk        = hmacSHA256(salt, ikm)
    val cek        = hmacSHA256(prk, ascii("Content-Encoding: aes128gcm") ++ Array[Byte](0, 1)).take(16)
    val nonce      = hmacSHA256(prk, ascii("Content-Encoding: nonce") ++ Array[Byte](0, 1)).take(12)
    val cipher     = Cipher.getInstance("AES/GCM/NoPadding")
    cipher.init(Cipher.ENCRYPT_MODE, SecretKeySpec(cek, "AES"), GCMParameterSpec(128, nonce))
    ByteBuffer
      .allocate(SaltBytes + 4 + 1 + PointBytes)
      .put(salt)
      .putInt(RecordSize)
      .put(PointBytes.toByte)
      .put(asPublic)
      .array ++ cipher.doFinal(message ++ Array(LastRecord))
  }

  private def hmacSHA256(key: Array[Byte], data: Array[Byte]): Array[Byte] = {
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(SecretKeySpec(key, "HmacSHA256"))
    mac.doFinal(data)
  }

  private def ascii(text: String): Array[Byte] = text.getBytes(US_ASCII)

  private[webpush] def decode(base64url: String): Array[Byte] =
    Base64.getUrlDecoder.decode(base64url)

  /**
    * The key agreement refuses a point that is not on the curve.
    */
  private[webpush] def publicKey(point: Array[Byte]): ECPublicKey = {
    val x = BigInteger(1, point.slice(1, 33))
    val y = BigInteger(1, point.slice(33, PointBytes))
    KeyFactory
      .getInstance("EC")
      .generatePublic(ECPublicKeySpec(ECPoint(x, y), p256))
      .asInstanceOf[ECPublicKey]
  }

  private[webpush] def pointOf(key: ECPublicKey): Array[Byte] =
    Array[Byte](4) ++ coordinate(key.getW.getAffineX) ++ coordinate(key.getW.getAffineY)

  // Always 32 bytes, without the sign that Java puts in front
  private def coordinate(value: BigInteger): Array[Byte] = {
    val bytes = value.toByteArray
    if (bytes.length > 32) bytes.takeRight(32) else Array.fill[Byte](32 - bytes.length)(0) ++ bytes
  }

}
