package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.{CurrencyCode, PriceMinor}
import moneystack.model.FreeText

final case class CreateMovementRequest(
    accountId: LedgerAccountId,
    counterAccountId: LedgerAccountId,
    amountMinor: PriceMinor,
    date: LocalDate,
    currency: Option[CurrencyCode],
    exchangeRate: Option[ExchangeRate],
    contactId: Option[ContactId],
    reference: Option[JournalRef],
    memo: Option[FreeText]
) {

  def newCashMovement: NewCashMovement = NewCashMovement(
    accountId = accountId,
    counterAccountId = counterAccountId,
    amountMinor = amountMinor,
    date = date,
    currency = currency,
    exchangeRate = exchangeRate,
    contactId = contactId,
    reference = reference,
    memo = memo
  )

}
