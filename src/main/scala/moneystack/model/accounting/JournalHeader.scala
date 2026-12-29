package moneystack.model.accounting

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.money.CurrencyCode
import moneystack.model.FreeText
import resourceserver.model.jose.Subject

final case class JournalHeader(
    id: JournalEntryId,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    currency: CurrencyCode,
    exchangeRate: ExchangeRate,
    source: JournalSource,
    sourceId: Option[UUID],
    createdBy: Option[Subject],
    createdAt: Instant
)
