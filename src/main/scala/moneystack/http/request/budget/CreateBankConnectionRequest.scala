package moneystack.http.request.budget

import moneystack.model.budget.BankProvider
import moneystack.model.Title

private final case class CreateBankConnectionRequest(
    provider: BankProvider,
    name: Option[Title],
    token: String,
    appToken: Option[String]
)
