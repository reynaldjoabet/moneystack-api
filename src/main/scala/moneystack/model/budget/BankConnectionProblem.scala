package moneystack.model.budget

import moneystack.model.KeyedEnum

/**
  * Why a connection doesn't load everything.
  */
enum BankConnectionProblem(val key: String) derives CanEqual {

  /**
    * The provider doesn't take the tokens any more. Nothing is loaded until there are new ones.
    */
  case TokensRefused extends BankConnectionProblem("tokens_refused")

  /**
    * One of the banks wants the user to log in again, at the provider.
    */
  case BankLoginNeeded extends BankConnectionProblem("bank_login_needed")

  /**
    * The user has stored as much as they may.
    */
  case StorageFull extends BankConnectionProblem("storage_full")

  /**
    * The provider didn't answer as it should. It is tried again.
    */
  case Unavailable extends BankConnectionProblem("unavailable")

}

object BankConnectionProblem extends KeyedEnum[BankConnectionProblem] {
  def key(a: BankConnectionProblem) = a.key
}
