package moneystack.service.accounting

import java.time.LocalDate

import moneystack.model.accounting.LedgerError

/**
  * The small checks the accounting services are written in, over plain `Either` inside a
  * transaction.
  */
private[service] object AccountingChecks {

  type R[A] = Either[LedgerError, A]

  val unit: R[Unit] = Right(())

  inline def check(ok: Boolean, ledgerError: => LedgerError): R[Unit] =
    if (ok) unit else Left(ledgerError)

  def period(from: LocalDate, to: LocalDate): R[Unit] =
    check(!from.isAfter(to), LedgerError.InvalidPeriod(from, to))

}
