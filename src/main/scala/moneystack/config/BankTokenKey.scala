package moneystack.config

import java.util.Base64

import scala.util.Try

import javax.crypto.spec.SecretKeySpec

/**
  * What the tokens of users' banks are encrypted with. Not a refined type, so that it is never
  * printed.
  */
final class BankTokenKey private (val secretKey: SecretKeySpec) {
  override def toString: String = "BankTokenKey(***)"
}

object BankTokenKey {

  private val KeyBytes = 32

  /**
    * @param encodedKey
    *   32 random bytes as Base64
    */
  def either(encodedKey: String): Either[String, BankTokenKey] =
    Try(Base64.getDecoder.decode(encodedKey)).toOption
      .filter(_.length == KeyBytes)
      // A key that somebody typed in to get on, such as 32 zeros
      .filter(_.distinct.length >= 8)
      .map(bytes => new BankTokenKey(SecretKeySpec(bytes, "AES")))
      .toRight("Should be 32 random bytes as Base64")

}
