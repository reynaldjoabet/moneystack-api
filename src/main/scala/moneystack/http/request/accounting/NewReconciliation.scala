package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*

final case class NewReconciliation(
    accountId: LedgerAccountId,
    periodStart: LocalDate,
    periodEnd: LocalDate,
    closingMinor: Long
)
