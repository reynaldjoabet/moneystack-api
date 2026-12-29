package moneystack.model.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.FreeText
import resourceserver.model.jose.Subject

/**
  * Closes the books through `lockThrough`. An optional window inside the locked period can be
  * temporarily reopened for adjustments.
  */
final case class LedgerLock(
    lockThrough: LocalDate,
    unlockFrom: Option[LocalDate],
    unlockTo: Option[LocalDate],
    reason: FreeText,
    updatedBy: Subject,
    updatedAt: Instant
) {

  def locks(date: LocalDate): Boolean = {
    val reopened = (unlockFrom, unlockTo) match {
      case (Some(from), Some(to)) => !date.isBefore(from) && !date.isAfter(to)
      case _                      => false
    }
    !date.isAfter(lockThrough) && !reopened
  }

}
