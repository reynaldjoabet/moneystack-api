package moneystack.model.budget

import moneystack.model.KeyedEnum

/**
  * What the worker still has to do before a connection can be used.
  */
enum BankConnectionStatus(val key: String) derives CanEqual {

  /**
    * The provider has not taken the tokens yet.
    */
  case Connecting extends BankConnectionStatus("connecting")

  /**
    * The provider is asked which accounts there are, and for their balances.
    */
  case LoadingAccounts extends BankConnectionStatus("loading_accounts")

  case Ready extends BankConnectionStatus("ready")

}

object BankConnectionStatus extends KeyedEnum[BankConnectionStatus] {
  def key(a: BankConnectionStatus) = a.key
}
