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
    * The provider doesn't take the ones that it has.
    */
  case NewTokensNeeded
  case TooManyBankConnections
  case OtherCurrency
  case SyncedJustNow

}
