package moneystack.service.budget

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{GeneralSecurityException, SecureRandom}

import zio.*
import zio.json.{DeriveJsonCodec, EncoderOps, JsonCodec}

import moneystack.client.banks.BankTokens
import moneystack.config.{BankTokenKey, BankTokenKeys}
import moneystack.model.budget.BankConnectionId
import resourceserver.model.JsonReader
import javax.crypto.spec.GCMParameterSpec
import javax.crypto.Cipher

/**
  * Encrypts the tokens of users with AES-256-GCM, so that whoever can only read the database, or a
  * backup of it, can't use them. They belong to one connection: tokens that somebody copies to
  * another one in the database can't be decrypted there.
  *
  * @param previousKey
  *   still accepted when decrypting during a key rotation; new encryptions always use
  *   `bankTokenKey`
  */
final class BankTokenCipher(
    bankTokenKey: BankTokenKey,
    previousKey: Option[BankTokenKey] = None
) {

  import BankTokenCipher.{*, given}

  /**
    * The nonce, new for every call, and then the encrypted tokens.
    */
  def encrypt(bankConnectionId: BankConnectionId, bankTokens: BankTokens): UIO[Array[Byte]] =
    ZIO.succeed {
      val nonce = new Array[Byte](NonceBytes)
      random.nextBytes(nonce)
      nonce ++ run(
        Cipher.ENCRYPT_MODE,
        bankTokenKey,
        bankConnectionId,
        nonce,
        bankTokens.toJson.getBytes(UTF_8)
      )
    }

  /**
    * None when they were encrypted with another key or for another connection, or were changed.
    */
  def decrypt(bankConnectionId: BankConnectionId, encrypted: Array[Byte]): Option[BankTokens] =
    decryptCheckingKey(bankConnectionId, encrypted).map((tokens, _) => tokens)

  /**
    * Also tells whether the tokens were encrypted with `previousKey` and should be re-encrypted
    * under the active key.
    */
  def decryptCheckingKey(
      bankConnectionId: BankConnectionId,
      encrypted: Array[Byte]
  ): Option[(BankTokens, Boolean)] =
    decryptWith(bankTokenKey, bankConnectionId, encrypted)
      .map(_ -> false)
      .orElse(
        previousKey.flatMap(decryptWith(_, bankConnectionId, encrypted).map(_ -> true))
      )

  private def decryptWith(
      key: BankTokenKey,
      bankConnectionId: BankConnectionId,
      encrypted: Array[Byte]
  ): Option[BankTokens] = {
    val (nonce, content) = encrypted.splitAt(NonceBytes)
    if (nonce.length < NonceBytes) None
    else
      try
        JsonReader
          .read[BankTokens](run(Cipher.DECRYPT_MODE, key, bankConnectionId, nonce, content))
          .toOption
      catch { case _: GeneralSecurityException => None }
  }

  private def run(
      mode: Int,
      key: BankTokenKey,
      bankConnectionId: BankConnectionId,
      nonce: Array[Byte],
      content: Array[Byte]
  ): Array[Byte] = {
    val cipher = Cipher.getInstance("AES/GCM/NoPadding")
    cipher.init(mode, key.secretKey, GCMParameterSpec(TagBits, nonce))
    cipher.updateAAD(bankConnectionId.value.toString.getBytes(UTF_8))
    cipher.doFinal(content)
  }

}

object BankTokenCipher {

  def apply(
      bankTokenKey: BankTokenKey,
      previousKey: Option[BankTokenKey] = None
  ): BankTokenCipher =
    new BankTokenCipher(bankTokenKey, previousKey)

  def apply(keys: BankTokenKeys): BankTokenCipher =
    new BankTokenCipher(keys.key, keys.previousKey)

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
