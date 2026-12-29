package moneystack.model.budget

import java.time.LocalDate

/**
  * Which days of a report are added up together.
  */
enum EntryDays derives CanEqual {

  case Each

  /**
    * From each of these days until the next, in order. The sum is dated with the first of them. The
    * first must not be after the start of the report.
    */
  case From(starts: List[LocalDate])

}
