package moneystack.banks

import java.util.{Base64, UUID}

import zio.*
import zio.test.*

import moneystack.model.budget.BankConnectionId

object BankTokenCipherSpec extends ZIOSpecDefault {

  private def encoded(bytes: Array[Byte]) = Base64.getEncoder.encodeToString(bytes)

  private def cipherOf(first: Int) =
    ZIO
      .fromEither(BankTokenCipher.either(encoded(Array.tabulate(32)(n => (n * 7 + first).toByte))))
      .mapError(RuntimeException(_))

  private val id = BankConnectionId(UUID.randomUUID())

  private val tokens =
    ZIO.fromEither(BankTokens.either("private", Some("other"))).mapError(RuntimeException(_))

  def spec = suite("BankTokenCipher")(
    test("gives back what it encrypted, and never encrypts twice to the same") {
      for {
        cipher     <- cipherOf(1)
        bankTokens <- tokens
        first      <- cipher.encrypt(id, bankTokens)
        second     <- cipher.encrypt(id, bankTokens)
        read        = cipher.decrypt(id, first)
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
        encrypted  <- cipher.encrypt(id, bankTokens)
        changed     = encrypted.indices.toList.map(index =>
                    encrypted.updated(index, (encrypted(index) ^ 1).toByte)
                  )
      } yield assertTrue(
        other.decrypt(id, encrypted).isEmpty,
        cipher.decrypt(BankConnectionId(UUID.randomUUID()), encrypted).isEmpty,
        changed.forall(cipher.decrypt(id, _).isEmpty),
        cipher.decrypt(id, Array.emptyByteArray).isEmpty,
        cipher.decrypt(id, encrypted.take(12)).isEmpty
      )
    },
    test("refuses a key that is too short or not random, without repeating it") {
      val wrong = List(
        "",
        "not base64!",
        encoded(new Array[Byte](32)),
        encoded(Array.tabulate(16)(_.toByte)),
        encoded(Array.tabulate(33)(_.toByte))
      )
      val problems = wrong.map(BankTokenCipher.either(_).swap.toOption)
      assertTrue(problems.forall(_.contains("Should be 32 random bytes as Base64")))
    },
    test("tokens are never printed, and can't add a line to a header") {
      for {
        bankTokens <- tokens
      } yield assertTrue(
        !bankTokens.toString.contains("private"),
        List("", "a b", "a\r\nX: y", "é", "x" * 2001).forall(BankTokens.either(_, None).isLeft),
        BankTokens.either("a", Some("b\n")).isLeft
      )
    }
  )

}
