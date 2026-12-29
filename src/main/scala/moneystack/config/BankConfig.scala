package moneystack.config

import zio.Config

import resourceserver.config.SettingReader

object BankConfig {

  /**
    * What the tokens of users' banks are encrypted with. None when users can't connect banks.
    */
  val config: Config[Option[BankTokenKey]] =
    SettingReader.secret("BANK_TOKENS_KEY")(BankTokenKey.either).optional

}
