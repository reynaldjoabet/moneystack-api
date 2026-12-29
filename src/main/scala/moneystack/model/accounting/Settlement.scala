package moneystack.model.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.money.{CurrencyCode, PriceMinor}
import moneystack.model.FreeText
import resourceserver.model.jose.Subject

/**
  * A customer receipt (kind = Invoice) or vendor payment (kind = Bill), allocated to open
  * documents.
  */
final case class Settlement(
    id: SettlementId,
    kind: DocumentKind,
    number: String,
    contactId: ContactId,
    date: LocalDate,
    currency: CurrencyCode,
    exchangeRate: ExchangeRate,
    accountId: LedgerAccountId,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    totalMinor: PriceMinor,
    entryId: JournalEntryId,
    fxEntryId: Option[JournalEntryId],
    voidedOn: Option[LocalDate],
    createdBy: Option[Subject],
    createdAt: Instant
)
