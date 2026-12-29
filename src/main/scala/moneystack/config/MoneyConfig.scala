package moneystack.config

import moneystack.model.money.CurrencyCode

/**
  * @param baseCurrency
  *   what the books are kept in, and what amounts are shown in when a request does not name a
  *   currency. It cannot change once the ledger has accounts: the server then refuses to start
  */
private[moneystack] final case class MoneyConfig(baseCurrency: CurrencyCode)
