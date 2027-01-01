package moneystack.http.request.budget

private final case class BankTokensBody(token: String, appToken: Option[String])
