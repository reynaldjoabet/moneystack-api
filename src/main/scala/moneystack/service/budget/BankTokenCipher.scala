package moneystack.service.budget

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{GeneralSecurityException, SecureRandom}

import zio.*
import zio.json.{DeriveJsonCodec, EncoderOps, JsonCodec}

import moneystack.client.banks.BankTokens
import moneystack.config.BankTokenKey
import moneystack.model.budget.BankConnectionId
import resourceserver.model.JsonReader
import javax.crypto.spec.GCMParameterSpec
import javax.crypto.Cipher

/**
  * Encrypts the tokens of users with AES-256-GCM, so that whoever can only read the database, or a
  * backup of it, can't use them. They belong to one connection: tokens that somebody copies to
  * another one in the database can't be decrypted there.
  */
final class BankTokenCipher(bankTokenKey: BankTokenKey) {

  import BankTokenCipher.{*, given}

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
    cipher.init(mode, bankTokenKey.secretKey, GCMParameterSpec(TagBits, nonce))
    cipher.updateAAD(bankConnectionId.value.toString.getBytes(UTF_8))
    cipher.doFinal(content)
  }

}

object BankTokenCipher {

  private val NonceBytes = 12
  private val TagBits    = 128
  private val random     = SecureRandom()

  // What is encrypted
  private final case class Document(token: String, appToken: Option[String])

  private given JsonCodec[BankTokens] =
    DeriveJsonCodec
      .gen[Document]
      .transformOrFail(
        document => BankTokens.either(document.token, document.appToken),
        bankTokens => Document(bankTokens.token, bankTokens.appToken)
      )

}
