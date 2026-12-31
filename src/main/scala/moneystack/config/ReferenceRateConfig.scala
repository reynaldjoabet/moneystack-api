package moneystack.config

import java.time.format.DateTimeParseException
import java.time.LocalDate
import java.util.concurrent.TimeUnit.SECONDS

import zio.Config

import resourceserver.config.database.DatabaseConfig
import resourceserver.config.SettingReader
import resourceserver.model.database.PoolSize
import resourceserver.model.NonNegativeDuration

/**
  * The settings of the job that loads exchange rates.
  *
  * @param database
  *   its user should only have rights on the rates
  * @param since
  *   the first day to load. None for the last 90 days, which is enough for a job that runs every
  *   day
  */
final case class ReferenceRateConfig(database: DatabaseConfig, since: Option[LocalDate])

object ReferenceRateConfig {

  val config: Config[ReferenceRateConfig] =
    (JobDatabaseConfig.config ++ SettingReader.text("RATES_SINCE")(date).optional).map(
      (database, since) =>
        ReferenceRateConfig(
          // One statement after the other, each with thousands of rows
          database.copy(poolSize = PoolSize(1), callTimeout = NonNegativeDuration(30, SECONDS)),
          since
        )
    )

  private def date(text: String): Either[String, LocalDate] =
    try Right(LocalDate.parse(text))
    catch { case _: DateTimeParseException => Left("Should be a date such as 2020-01-31") }

}
