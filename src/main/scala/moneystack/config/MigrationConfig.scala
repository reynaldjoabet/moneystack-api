package moneystack.config

import zio.Config

import resourceserver.config.SettingReader
import resourceserver.model.database.DatabaseUser

/**
  * The login of the user that owns the tables. With it, the server brings them up to date when it
  * starts. Only for development: in production a job does that, so that a server that is broken
  * into cannot change the tables or the books.
  *
  * @param password
  *   has no default
  */
private[moneystack] final case class MigrationConfig(owner: DatabaseUser, password: Config.Secret)

private[moneystack] object MigrationConfig {

  private val OwnerSetting: String    = "DATABASE_OWNER"
  private val PasswordSetting: String = "DATABASE_OWNER_PASSWORD"

  // ServerConfig checks the word. Read here as well, so that this is reported together with every other mistake
  private val isDevelopment: Config[Boolean] =
    Config.string("ENVIRONMENT").withDefault("production").map(_ == "development")

  /**
    * None when both settings are left out: the tables must then be there already.
    */
  val config: Config[Option[MigrationConfig]] =
    (isDevelopment ++
      SettingReader.text(OwnerSetting)(DatabaseUser.either).optional ++
      SettingReader
        .secret(PasswordSetting)(text =>
          Either.cond(text.nonEmpty, Config.Secret(text), "Should not be empty")
        )
        .optional).mapOrFail {
      case (_, None, None)                     => Right(None)
      case (true, Some(owner), Some(password)) => Right(Some(MigrationConfig(owner, password)))
      case (true, Some(_), None)               => missing(PasswordSetting, OwnerSetting)
      case (true, None, Some(_))               => missing(OwnerSetting, PasswordSetting)
      case (false, Some(_), None)              => Left(onlyInDevelopment(OwnerSetting))
      case (false, None, Some(_))              => Left(onlyInDevelopment(PasswordSetting))
      case (false, Some(_), Some(_))           =>
        Left(
          Config.Error.And(onlyInDevelopment(OwnerSetting), onlyInDevelopment(PasswordSetting))
        )
    }

  private def missing(name: String, other: String): Either[Config.Error, Nothing] =
    Left(SettingReader.invalidSetting(name, s"Should be set together with $other"))

  private def onlyInDevelopment(name: String): Config.Error =
    SettingReader.invalidSetting(name, "Should only be set with ENVIRONMENT=development")

}
