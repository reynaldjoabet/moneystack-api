package moneystack.client.banks

import moneystack.model.budget.ProviderAccount

/**
  * @param bankTokens
  *   those to use from now on, which can differ from what the user has
  * @param accounts
  *   None when they still have to be asked for
  */
final case class ConnectedProvider(bankTokens: BankTokens, accounts: Option[List[ProviderAccount]])
