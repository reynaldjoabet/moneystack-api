package moneystack.service.accounting

import java.time.LocalDate

import moneystack.model.accounting.LedgerError

/**
  * The small checks the accounting services are written in, over plain `Either` inside a
  * transaction.
  */
private[service] object AccountingChecks {

  type LedgerResult[A] = Either[LedgerError, A]

  val unit: LedgerResult[Unit] = Right(())

  inline def check(ok: Boolean, ledgerError: => LedgerError): LedgerResult[Unit] =
    if (ok) unit else Left(ledgerError)

  def checkPeriod(from: LocalDate, to: LocalDate): LedgerResult[Unit] =
    check(!from.isAfter(to), LedgerError.InvalidPeriod(from, to))

}
