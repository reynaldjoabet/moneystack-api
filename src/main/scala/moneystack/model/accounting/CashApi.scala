package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.{CurrencyCode, PriceMinor}
import moneystack.model.text.FreeText

/**
  * The request and response shapes of money in and out, transfers and reconciliations.
  */
object CashApi {

  /**
    * Money into (or out of) `accountId`, a cash, bank or card account, against `counterAccountId`
    * (income for money in, expense for money out, or any other non-money account). `currency`
    * defaults to the money account's.
    */
  final case class NewMovement(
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

  /**
    * Posted in the source account's currency; the destination must share it or be in base currency.
    */
  final case class NewTransfer(
      fromAccountId: LedgerAccountId,
      toAccountId: LedgerAccountId,
      amountMinor: PriceMinor,
      date: LocalDate,
      exchangeRate: Option[ExchangeRate],
      reference: Option[JournalRef],
      memo: Option[FreeText]
  )

  final case class NewReconciliation(
      accountId: LedgerAccountId,
      periodStart: LocalDate,
      periodEnd: LocalDate,
      closingMinor: Long
  )

}
