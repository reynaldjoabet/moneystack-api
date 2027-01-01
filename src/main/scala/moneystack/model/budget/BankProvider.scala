package moneystack.model.budget

import zio.*

import moneystack.model.KeyedEnum

/**
  * Who hands out the transactions of a user's banks.
  *
  * @param pause
  *   how long to wait between two requests with the same tokens
  */
enum BankProvider(val key: String, val pause: Duration) derives CanEqual {

  /**
    * Banks of the USA and Canada. About 24 requests a day are fine, and the first time needs 5.
    */
  case SimpleFin extends BankProvider("simplefin", 2.seconds)

  /**
    * Banks of many countries.
    */
  case LunchFlow extends BankProvider("lunch_flow", 1.second)

  /**
    * A bank of Ukraine.
    */
  case Monobank extends BankProvider("monobank", 61.seconds)

  /**
    * Banks of New Zealand.
    */
  case Akahu extends BankProvider("akahu", 1.second)

}

object BankProvider extends KeyedEnum[BankProvider] { def key(a: BankProvider) = a.key }
