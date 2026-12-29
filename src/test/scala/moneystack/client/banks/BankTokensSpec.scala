package moneystack.client.banks

import zio.*
import zio.test.*

object BankTokensSpec extends ZIOSpecDefault {

  private val tokens =
    ZIO.fromEither(BankTokens.either("private", Some("other"))).mapError(RuntimeException(_))

  def spec = suite("BankTokens")(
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
