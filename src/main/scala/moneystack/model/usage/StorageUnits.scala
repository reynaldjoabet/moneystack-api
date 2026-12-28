package moneystack.model.usage

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

/**
  * How much a user has stored. A transaction or another plain row is 1. What every report or import
  * goes through again and again, such as an account or a rule, counts for many; see
  * `UsageRepository`.
  */
type StorageUnits = StorageUnits.T
object StorageUnits extends RefinedType[Long, GreaterEqual[0L]] {

  given CanEqual[StorageUnits, StorageUnits] = CanEqual.derived

  extension (storageUnits: StorageUnits) {

    def reaches(allowedStorageUnits: StorageUnits): Boolean =
      storageUnits.value >= allowedStorageUnits.value

    def fitsIn(allowedStorageUnits: StorageUnits): Boolean =
      storageUnits.value <= allowedStorageUnits.value

  }

}
