package moneystack.model.budget

import moneystack.model.KeyedEnum

/**
  * Who hands out the transactions of a user's banks.
  */
enum BankProvider(val key: String) derives CanEqual {

  /**
    * Banks of the USA and Canada.
    */
  case SimpleFin extends BankProvider("simplefin")

  /**
    * Banks of many countries.
    */
  case LunchFlow extends BankProvider("lunch_flow")

  /**
    * A bank of Ukraine.
    */
  case Monobank extends BankProvider("monobank")

  /**
    * Banks of New Zealand.
    */
  case Akahu extends BankProvider("akahu")

}

object BankProvider extends KeyedEnum[BankProvider] { def key(a: BankProvider) = a.key }
