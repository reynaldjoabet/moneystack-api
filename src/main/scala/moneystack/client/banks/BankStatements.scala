package moneystack.client.banks

import moneystack.model.budget.ProviderAccountId

/**
  * @param failedAccountIds
  *   those that were asked for and could not be loaded
  * @param bankLoginNeeded
  *   one of the banks wants the user to log in again
  * @param detail
  *   what the provider says to the user
  */
final case class BankStatements(
    accountStatements: List[AccountStatement],
    failedAccountIds: List[ProviderAccountId] = Nil,
    bankLoginNeeded: Boolean = false,
    detail: Option[String] = None
)
