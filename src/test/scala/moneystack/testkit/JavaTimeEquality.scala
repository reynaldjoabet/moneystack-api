package moneystack.testkit

import java.time.{Instant, LocalDate}

/**
  * Lets a spec that extends it compare days and moments, which `strictEquality` refuses for types
  * from Java.
  *
  * A trait and not an object to import from: the compiler (3.9.0) says that the import is unused
  * when the comparison is inside `assertTrue`, and warnings are errors.
  */
trait JavaTimeEquality {

  given CanEqual[Instant, Instant]     = CanEqual.derived
  given CanEqual[LocalDate, LocalDate] = CanEqual.derived

}
