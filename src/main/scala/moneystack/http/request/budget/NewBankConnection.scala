package moneystack.http.request.budget

import moneystack.client.banks.BankTokens
import moneystack.model.budget.*
import moneystack.model.Title

/**
  * Without the tokens as text, so that they are not printed with the rest.
  */
final case class NewBankConnection(
    provider: BankProvider,
    name: Option[Title],
    bankTokens: BankTokens
)
