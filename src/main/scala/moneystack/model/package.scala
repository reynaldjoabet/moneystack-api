package moneystack.model

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

// Small types that every feature uses.

/**
  * A name or short title.
  */
type Title = Title.T
object Title extends RefinedSubtype[String, Not[Blank] & MaxLength[200]] {
  given CanEqual[T, T] = CanEqual.derived
}

/**
  * A note or description.
  */
type FreeText = FreeText.T
object FreeText extends RefinedSubtype[String, Not[Blank] & MaxLength[8000]] {
  given CanEqual[T, T] = CanEqual.derived
}

/**
  * An email address.
  */
type Email = Email.T
object Email
    extends RefinedSubtype[
      String,
      Not[Blank] & MaxLength[254] & Match["""^[^@\s]+@[^@\s]+\.[^@\s]+$"""]
    ] {
  given CanEqual[T, T] = CanEqual.derived
}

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
