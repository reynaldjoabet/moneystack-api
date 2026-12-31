package moneystack.service.budget

import java.util.{Base64, UUID}

import zio.*
import zio.test.*

import moneystack.client.banks.BankTokens
import moneystack.config.BankTokenKey
import moneystack.model.budget.BankConnectionId

object BankTokenCipherSpec extends ZIOSpecDefault {

  private def encoded(bytes: Array[Byte]) = Base64.getEncoder.encodeToString(bytes)

  private def keyOf(first: Int) =
    ZIO
      .fromEither(BankTokenKey.either(encoded(Array.tabulate(32)(n => (n * 7 + first).toByte))))
      .mapError(RuntimeException(_))

  private def cipherOf(first: Int) = keyOf(first).map(BankTokenCipher(_))

  private val bankConnectionId = BankConnectionId(UUID.randomUUID())

  private val tokens =
    ZIO.fromEither(BankTokens.either("private", Some("other"))).mapError(RuntimeException(_))

  def spec = suite("BankTokenCipher")(
    test("gives back what it encrypted, and never encrypts twice to the same") {
      for {
        cipher     <- cipherOf(1)
        bankTokens <- tokens
        first      <- cipher.encrypt(bankConnectionId, bankTokens)
        second     <- cipher.encrypt(bankConnectionId, bankTokens)
        read        = cipher.decryptCheckingKey(bankConnectionId, first)
      } yield assertTrue(
        read.map((found, rotated) => (found.token, found.appToken, rotated)) ==
          Some(("private", Some("other"), false)),
        first.toList != second.toList,
        !String(first, "ISO-8859-1").contains("private")
      )
    },
    test("decrypts with the previous key during rotation and signals re-encryption") {
      for {
        oldKey     <- keyOf(1)
        newKey     <- keyOf(2)
        oldCipher   = BankTokenCipher(oldKey)
        rotating    = BankTokenCipher(newKey, Some(oldKey))
        newOnly     = BankTokenCipher(newKey)
        bankTokens <- tokens
        withOld    <- oldCipher.encrypt(bankConnectionId, bankTokens)
        withNew    <- rotating.encrypt(bankConnectionId, bankTokens)
      } yield assertTrue(
        rotating.decryptCheckingKey(bankConnectionId, withOld).map((t, rot) => (t.token, rot)) ==
          Some(("private", true)),
        rotating.decryptCheckingKey(bankConnectionId, withNew).map((t, rot) => (t.token, rot)) ==
          Some(("private", false)),
        newOnly.decrypt(bankConnectionId, withOld).isEmpty,
        newOnly.decrypt(bankConnectionId, withNew).map(_.token).contains("private")
      )
    },
    test("refuses another key, another connection, and every changed byte") {
      for {
        cipher     <- cipherOf(1)
        other      <- cipherOf(2)
        bankTokens <- tokens
        encrypted  <- cipher.encrypt(bankConnectionId, bankTokens)
        changed     = encrypted.indices.toList.map(index =>
                    encrypted.updated(index, (encrypted(index) ^ 1).toByte)
                  )
      } yield assertTrue(
        other.decrypt(bankConnectionId, encrypted).isEmpty,
        cipher.decrypt(BankConnectionId(UUID.randomUUID()), encrypted).isEmpty,
        changed.forall(cipher.decrypt(bankConnectionId, _).isEmpty),
        cipher.decrypt(bankConnectionId, Array.emptyByteArray).isEmpty,
        cipher.decrypt(bankConnectionId, encrypted.take(12)).isEmpty
      )
    }
  )

}
