package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.CurrencyCode
import moneystack.model.FreeText

/**
  * `exchangeRate` overrides the stored daily rate; ignored for base-currency entries.
  */
final case class PostJournalEntryRequest(
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    currency: CurrencyCode,
    exchangeRate: Option[ExchangeRate],
    lines: List[JournalLine]
)
