package moneystack.repository.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.accounting.*
import moneystack.model.FreeText
import moneystack.repository.codecs.given
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.DbCodec

/**
  * The single `ledger_lock` row, whose columns are all NULL while the books are open.
  */
private[repository] final case class LedgerLockRow(
    lockThrough: Option[LocalDate],
    unlockFrom: Option[LocalDate],
    unlockTo: Option[LocalDate],
    reason: Option[FreeText],
    updatedBy: Option[Subject],
    updatedAt: Option[Instant]
) derives DbCodec {

  def toLock: Option[LedgerLock] =
    for {
      through <- lockThrough
      why     <- reason
      by      <- updatedBy
      at      <- updatedAt
    } yield LedgerLock(through, unlockFrom, unlockTo, why, by, at)

}
