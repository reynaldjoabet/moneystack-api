package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.FreeText

/**
  * @param exchangeRate
  *   overrides the stored daily rate; ignored for base-currency entries
  */
final case class NewJournalEntry(
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    currency: CurrencyCode,
    exchangeRate: Option[ExchangeRate],
    lines: List[JournalLine]
)
