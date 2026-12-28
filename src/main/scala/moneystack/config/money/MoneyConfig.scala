package moneystack.config.money

import zio.Config

import moneystack.model.money.CurrencyCode
import resourceserver.config.SettingReader

/**
  * @param baseCurrency
  *   what the books are kept in, and what amounts are shown in when a request does not name a
  *   currency. It cannot change once the ledger has accounts: the server then refuses to start
  */
final case class MoneyConfig(baseCurrency: CurrencyCode)

object MoneyConfig {

  val config: Config[MoneyConfig] =
    SettingReader
      .text("BASE_CURRENCY")(CurrencyCode.either)
      .withDefault(CurrencyCode.USD)
      .map(MoneyConfig(_))

}
