package moneystack.http.request.budget

private final case class ReplaceBankTokensRequest(token: String, appToken: Option[String])
