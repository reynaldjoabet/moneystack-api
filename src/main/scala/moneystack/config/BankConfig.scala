package moneystack.config

import zio.Config

import resourceserver.config.SettingReader

object BankConfig {

  private val KeySetting         = "BANK_TOKENS_KEY"
  private val PreviousKeySetting = "BANK_TOKENS_PREVIOUS_KEY"

  /**
    * What the tokens of users' banks are encrypted with. None when users can't connect banks.
    */
  val config: Config[Option[BankTokenKeys]] =
    (SettingReader.secret(KeySetting)(BankTokenKey.either).optional ++
      SettingReader.secret(PreviousKeySetting)(BankTokenKey.either).optional).mapOrFail {
      case (None, None)          => Right(None)
      case (Some(key), previous) => Right(Some(BankTokenKeys(key, previous)))
      case (None, Some(_))       =>
        Left(
          SettingReader.invalidSetting(
            PreviousKeySetting,
            s"Requires $KeySetting to be set as well"
          )
        )
    }

  /**
    * Required for the dedicated bank-sync worker.
    */
  val required: Config[BankTokenKeys] =
    (SettingReader.secret(KeySetting)(BankTokenKey.either) ++
      SettingReader.secret(PreviousKeySetting)(BankTokenKey.either).optional)
      .map(BankTokenKeys(_, _))

}
