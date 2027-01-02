package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.{CurrencyCode, PriceMinor}
import moneystack.model.FreeText

/**
  * Money into or out of an account.
  *
  * @param accountId
  *   a cash, bank or card account
  * @param counterAccountId
  *   income for money in, expense for money out, or any other non-money account
  * @param currency
  *   None is that of the money account
  */
final case class NewCashMovement(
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
