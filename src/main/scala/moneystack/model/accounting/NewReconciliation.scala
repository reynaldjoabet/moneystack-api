package moneystack.model.accounting

import java.time.LocalDate

final case class NewReconciliation(
    accountId: LedgerAccountId,
    periodStart: LocalDate,
    periodEnd: LocalDate,
    closingMinor: Long
)
