package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.FreeText

final case class SetLedgerLockRequest(
    lockThrough: LocalDate,
    unlockFrom: Option[LocalDate],
    unlockTo: Option[LocalDate],
    reason: FreeText
)
