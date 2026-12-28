package moneystack.banks

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{GeneralSecurityException, SecureRandom}
import java.util.Base64

import scala.util.Try

import zio.*
import zio.json.EncoderOps

import moneystack.model.budget.BankConnectionId
import resourceserver.model.JsonReader
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}
import javax.crypto.Cipher

/**
  * Encrypts the tokens of users with AES-256-GCM, so that whoever can only read the database, or a
  * backup of it, can't use them. They belong to one connection: tokens that somebody copies to
  * another one in the database can't be decrypted there.
  */
final class BankTokenCipher private (key: SecretKeySpec) {

  import BankTokenCipher.*

  /**
    * The nonce, new for every call, and then the encrypted tokens.
    */
  def encrypt(bankConnectionId: BankConnectionId, bankTokens: BankTokens): UIO[Array[Byte]] =
    ZIO.succeed {
      val nonce = new Array[Byte](NonceBytes)
      random.nextBytes(nonce)
      nonce ++ run(Cipher.ENCRYPT_MODE, bankConnectionId, nonce, bankTokens.toJson.getBytes(UTF_8))
    }

  /**
    * None when they were encrypted with another key or for another connection, or were changed.
    */
  def decrypt(bankConnectionId: BankConnectionId, encrypted: Array[Byte]): Option[BankTokens] = {
    val (nonce, content) = encrypted.splitAt(NonceBytes)
    if (nonce.length < NonceBytes) None
    else
      try
        JsonReader
          .read[BankTokens](run(Cipher.DECRYPT_MODE, bankConnectionId, nonce, content))
          .toOption
      catch { case _: GeneralSecurityException => None }
  }

  private def run(
      mode: Int,
      bankConnectionId: BankConnectionId,
      nonce: Array[Byte],
      content: Array[Byte]
  ): Array[Byte] = {
    val cipher = Cipher.getInstance("AES/GCM/NoPadding")
    cipher.init(mode, key, GCMParameterSpec(TagBits, nonce))
    cipher.updateAAD(bankConnectionId.value.toString.getBytes(UTF_8))
    cipher.doFinal(content)
  }

}

object BankTokenCipher {

  private val KeyBytes   = 32
  private val NonceBytes = 12
  private val TagBits    = 128
  private val random     = SecureRandom()

  /**
    * @param encodedKey
    *   32 random bytes as Base64
    */
  def either(encodedKey: String): Either[String, BankTokenCipher] =
    Try(Base64.getDecoder.decode(encodedKey)).toOption
      .filter(_.length == KeyBytes)
      // A key that somebody typed in to get on, such as 32 zeros
      .filter(_.distinct.length >= 8)
      .map(bytes => new BankTokenCipher(SecretKeySpec(bytes, "AES")))
      .toRight("Should be 32 random bytes as Base64")

}
