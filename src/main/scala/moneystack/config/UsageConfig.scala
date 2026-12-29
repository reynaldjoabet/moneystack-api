package moneystack.config

import moneystack.model.StorageUnits
import resourceserver.model.ConcurrentRequestLimit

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
private[moneystack] final case class UsageConfig(
    maxRequests: ConcurrentRequestLimit,
    maxStored: StorageUnits,
    maxHeavy: ConcurrentRequestLimit
) derives CanEqual
