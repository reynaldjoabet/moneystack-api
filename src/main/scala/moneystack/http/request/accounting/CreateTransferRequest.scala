package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.PriceMinor
import moneystack.model.FreeText

/**
  * Posted in the source account's currency; the destination must share it or be in base currency.
  */
final case class CreateTransferRequest(
    fromAccountId: LedgerAccountId,
    toAccountId: LedgerAccountId,
    amountMinor: PriceMinor,
    date: LocalDate,
    exchangeRate: Option[ExchangeRate],
    reference: Option[JournalRef],
    memo: Option[FreeText]
) {

  def toNewCashTransfer: NewCashTransfer = NewCashTransfer(
    fromAccountId = fromAccountId,
    toAccountId = toAccountId,
    amountMinor = amountMinor,
    date = date,
    exchangeRate = exchangeRate,
    reference = reference,
    memo = memo
  )

}
