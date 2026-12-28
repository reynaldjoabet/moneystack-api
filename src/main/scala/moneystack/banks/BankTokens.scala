package moneystack.banks

import zio.json.{DeriveJsonCodec, JsonCodec}

/**
  * What a provider wants to see before it hands out a user's transactions. Not a refined type, so
  * that it is never printed.
  *
  * @param token
  *   what the provider gave the user. For SimpleFIN, after [[BankClient.connect]], the address with
  *   the password in it
  * @param appToken
  *   the second one, which only Akahu has
  */
final class BankTokens private (val token: String, val appToken: Option[String]) {
  override def toString: String = "BankTokens(***)"
}

object BankTokens {

  // What a header can hold. The longest that any provider has is an address
  private val Token = "[\\x21-\\x7E]{1,2000}".r

  def either(token: String, appToken: Option[String]): Either[String, BankTokens] =
    Either.cond(
      Token.matches(token) && appToken.forall(Token.matches),
      new BankTokens(token, appToken),
      "a token should be printable ASCII without spaces, at most 2000 characters"
    )

  // Only for what is encrypted
  private final case class Document(token: String, appToken: Option[String])

  private[banks] given JsonCodec[BankTokens] =
    DeriveJsonCodec
      .gen[Document]
      .transformOrFail(
        document => either(document.token, document.appToken),
        bankTokens => Document(bankTokens.token, bankTokens.appToken)
      )

}
