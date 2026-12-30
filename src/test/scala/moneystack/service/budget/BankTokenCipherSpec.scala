package moneystack.service.budget

import java.util.{Base64, UUID}

import zio.*
import zio.test.*

import moneystack.client.banks.BankTokens
import moneystack.config.BankTokenKey
import moneystack.model.budget.BankConnectionId

object BankTokenCipherSpec extends ZIOSpecDefault {

  private def encoded(bytes: Array[Byte]) = Base64.getEncoder.encodeToString(bytes)

  private def cipherOf(first: Int) =
    ZIO
      .fromEither(BankTokenKey.either(encoded(Array.tabulate(32)(n => (n * 7 + first).toByte))))
      .mapBoth(RuntimeException(_), BankTokenCipher(_))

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
        read        = cipher.decrypt(bankConnectionId, first)
      } yield assertTrue(
        read.map(found => (found.token, found.appToken)) == Some(("private", Some("other"))),
        first.toList != second.toList,
        !String(first, "ISO-8859-1").contains("private")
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
