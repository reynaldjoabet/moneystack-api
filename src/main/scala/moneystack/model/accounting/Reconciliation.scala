package moneystack.model.accounting

import java.time.{Instant, LocalDate}

import resourceserver.model.jose.Subject

/**
  * Matching a bank statement against the ledger: lines on the account up to `periodEnd` are ticked
  * off until opening balance plus ticked lines equals the statement's closing balance. Amounts are
  * in the account's currency.
  */
final case class Reconciliation(
    id: ReconciliationId,
    accountId: LedgerAccountId,
    periodStart: LocalDate,
    periodEnd: LocalDate,
    openingMinor: Long,
    closingMinor: Long,
    status: ReconciliationStatus,
    createdBy: Subject,
    createdAt: Instant,
    closedAt: Option[Instant]
)
