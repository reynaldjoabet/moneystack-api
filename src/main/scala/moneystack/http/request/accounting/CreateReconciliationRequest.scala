package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*

final case class CreateReconciliationRequest(
    accountId: LedgerAccountId,
    periodStart: LocalDate,
    periodEnd: LocalDate,
    closingMinor: Long
) {

  def toNewReconciliation: NewReconciliation = NewReconciliation(
    accountId = accountId,
    periodStart = periodStart,
    periodEnd = periodEnd,
    closingMinor = closingMinor
  )

}
