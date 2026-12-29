package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.model.money.CurrencyCode
import moneystack.model.FreeText

final case class PostJournalBody(
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    currency: CurrencyCode,
    exchangeRate: Option[ExchangeRate],
    lines: List[JournalLine]
)
