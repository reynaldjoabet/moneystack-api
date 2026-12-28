package moneystack.config.usage

import zio.Config

import moneystack.model.usage.StorageUnits
import resourceserver.config.SettingReader
import resourceserver.model.RequestLimit

/**
  * What users may take of a server that they share.
  *
  * @param maxRequests
  *   how many requests of one user each server works on at the same moment
  * @param maxStored
  *   how much one user may keep in the portfolio and the budget together
  * @param maxHeavy
  *   how many requests that load much of a user's data each server works on at the same moment, for
  *   all users together
  */
final case class UsageConfig(
    maxRequests: RequestLimit,
    maxStored: StorageUnits,
    maxHeavy: RequestLimit
) derives CanEqual

object UsageConfig {

  val config: Config[UsageConfig] =
    (SettingReader
      .number("MAX_REQUESTS_PER_USER")(RequestLimit.either)
      .withDefault(RequestLimit(6)) ++
      SettingReader
        .number("MAX_STORED_PER_USER")(number => StorageUnits.either(number.toLong))
        .withDefault(StorageUnits(50000L)) ++
      SettingReader
        .number("MAX_HEAVY_REQUESTS")(RequestLimit.either)
        .withDefault(RequestLimit(8))).map(UsageConfig(_, _, _))

}
