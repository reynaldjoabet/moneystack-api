package moneystack.http.response.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.accounting.{
  ContactId,
  Document,
  DocumentId,
  DocumentKind,
  ExchangeRate,
  JournalEntryId,
  JournalRef
}
import moneystack.model.money.{AmountMinor, CurrencyCode, PriceMinor}
import moneystack.model.FreeText
import resourceserver.model.jose.Subject

/**
  * A [[Document]] without `controlBaseMinor`, which only serves to work out what is still open.
  */
final case class DocumentResponse(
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
    entryId: JournalEntryId,
    voidedOn: Option[LocalDate],
    createdBy: Option[Subject],
    createdAt: Instant
)

object DocumentResponse {

  def from(document: Document): DocumentResponse = DocumentResponse(
    id = document.id,
    kind = document.kind,
    number = document.number,
    contactId = document.contactId,
    date = document.date,
    dueDate = document.dueDate,
    currency = document.currency,
    exchangeRate = document.exchangeRate,
    reference = document.reference,
    memo = document.memo,
    subtotalMinor = document.subtotalMinor,
    taxMinor = document.taxMinor,
    totalMinor = document.totalMinor,
    entryId = document.entryId,
    voidedOn = document.voidedOn,
    createdBy = document.createdBy,
    createdAt = document.createdAt
  )

}
