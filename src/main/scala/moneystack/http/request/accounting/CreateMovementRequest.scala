package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.{CurrencyCode, PriceMinor}
import moneystack.model.FreeText

/**
  * Money into (or out of) `accountId`, a cash, bank or card account, against `counterAccountId`
  * (income for money in, expense for money out, or any other non-money account). `currency`
  * defaults to the money account's.
  */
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
)
