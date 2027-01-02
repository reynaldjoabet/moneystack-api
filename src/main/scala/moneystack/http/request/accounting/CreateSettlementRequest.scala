package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.FreeText

/**
  * @param accountId
  *   the cash, bank or card account the money moved through
  */
final case class CreateSettlementRequest(
    contactId: ContactId,
    date: LocalDate,
    accountId: LedgerAccountId,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    exchangeRate: Option[ExchangeRate],
    allocations: List[NewAllocation]
) {

  def toNewSettlement: NewSettlement = NewSettlement(
    contactId = contactId,
    date = date,
    accountId = accountId,
    reference = reference,
    memo = memo,
    exchangeRate = exchangeRate,
    allocations = allocations
  )

}
