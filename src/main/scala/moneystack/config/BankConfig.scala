package moneystack.config

import zio.Config

import moneystack.banks.BankTokenCipher
import resourceserver.config.SettingReader

object BankConfig {

  /**
    * What the tokens of users' banks are encrypted with. None when users can't connect banks.
    */
  val config: Config[Option[BankTokenCipher]] =
    SettingReader.secret("BANK_TOKENS_KEY")(BankTokenCipher.either).optional

}
