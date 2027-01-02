package moneystack.model.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.money.{AmountMinor, CurrencyCode, PriceMinor}
import moneystack.model.FreeText
import resourceserver.model.jose.Subject

/**
  * @param controlBaseMinor
  *   what the receivable/payable line was booked at in base currency; settlements draw it down
  *   exactly so fully paid documents leave no rounding residue
  */
final case class Document(
    id: DocumentId,
    kind: DocumentKind,
    number: String,
    contactId: ContactId,
    date: LocalDate,
    dueDate: LocalDate,
    currency: CurrencyCode,
    exchangeRate: ExchangeRate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    subtotalMinor: AmountMinor,
    taxMinor: AmountMinor,
    totalMinor: PriceMinor,
    controlBaseMinor: AmountMinor,
    entryId: JournalEntryId,
    voidedOn: Option[LocalDate],
    createdBy: Option[Subject],
    createdAt: Instant
)
