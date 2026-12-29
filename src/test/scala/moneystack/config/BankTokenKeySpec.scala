package moneystack.config

import java.util.Base64

import zio.test.*

object BankTokenKeySpec extends ZIOSpecDefault {

  private def encoded(bytes: Array[Byte]) = Base64.getEncoder.encodeToString(bytes)

  def spec = suite("BankTokenKey")(
    test("refuses a key that is too short or not random, without repeating it") {
      val wrong = List(
        "",
        "not base64!",
        encoded(new Array[Byte](32)),
        encoded(Array.tabulate(16)(_.toByte)),
        encoded(Array.tabulate(33)(_.toByte))
      )
      val problems = wrong.map(BankTokenKey.either(_).swap.toOption)
      assertTrue(problems.forall(_.contains("Should be 32 random bytes as Base64")))
    },
    test("is never printed") {
      val key = encoded(Array.tabulate(32)(_.toByte))
      assertTrue(BankTokenKey.either(key).map(_.toString) == Right("BankTokenKey(***)"))
    }
  )

}
