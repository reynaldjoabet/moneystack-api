package moneystack.model.text

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

// Text that people write, for every feature that keeps some.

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

type Email = Email.T
object Email
    extends RefinedSubtype[
      String,
      Not[Blank] & MaxLength[254] & Match["""^[^@\s]+@[^@\s]+\.[^@\s]+$"""]
    ] {
  given CanEqual[T, T] = CanEqual.derived
}
