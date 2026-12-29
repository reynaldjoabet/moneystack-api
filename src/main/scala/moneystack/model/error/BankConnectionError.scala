package moneystack.model.error

import moneystack.model.budget.*

enum BankConnectionError derives CanEqual {

  case BankConnectionNotFound(id: BankConnectionId)
  case ConnectedBankAccountNotFound(id: ConnectedBankAccountId)
  case BudgetAccountNotFound(id: BudgetAccountId)

  /**
    * This server has no key to encrypt tokens with.
    */
  case NotSetUp

  /**
    * The provider says that they are wrong, or they can't be right.
    */
  case TokensRefused(provider: BankProvider)
  case TooManyRequests
  case ProviderUnavailable
  case TooManyBankConnections
  case OtherCurrency
  case SyncedJustNow

}
