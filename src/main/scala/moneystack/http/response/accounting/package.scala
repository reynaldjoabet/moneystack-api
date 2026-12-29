package moneystack.http.response.accounting

import java.time.{Instant, LocalDate}

import zio.json.*

import moneystack.http.request.accounting.{DocumentPayload, NewDocument}
import moneystack.http.JsonBody
import moneystack.model.accounting.*
import moneystack.model.Frequency
import resourceserver.model.jose.Subject
import io.github.iltotore.iron.zioJson.given

given JsonEncoder[RootType] = JsonEncoder.string.contramap(_.toString.toLowerCase)

given JsonEncoder[DocumentStatus] = JsonEncoder.string.contramap {
  case DocumentStatus.Open          => "open"
  case DocumentStatus.PartiallyPaid => "partially_paid"
  case DocumentStatus.Paid          => "paid"
  case DocumentStatus.Void          => "void"
}

// ---- ledger ----
given JsonEncoder[LedgerAccount]     = DeriveJsonEncoder.gen[LedgerAccount]
given JsonEncoder[PostedJournalLine] = DeriveJsonEncoder.gen[PostedJournalLine]
given JsonEncoder[JournalHeader]     = DeriveJsonEncoder.gen[JournalHeader]

private final case class Lines(lines: List[PostedJournalLine]) derives JsonEncoder

// The fields of the header and the lines, in one object
given JsonEncoder[JournalEntry] =
  JsonBody.withFields[JournalEntry, Lines](
    JsonEncoder[JournalHeader].contramap(_.header),
    e => Lines(e.lines)
  )

given JsonEncoder[FxRate]     = DeriveJsonEncoder.gen[FxRate]
given JsonEncoder[LedgerLock] = DeriveJsonEncoder.gen[LedgerLock]

given JsonEncoder[ReportLine] =
  DeriveJsonEncoder.gen[ReportLine]

given JsonEncoder[ReportSection] =
  DeriveJsonEncoder.gen[ReportSection]

given JsonEncoder[TrialBalanceLine] =
  DeriveJsonEncoder.gen[TrialBalanceLine]

given JsonEncoder[TrialBalance] =
  DeriveJsonEncoder.gen[TrialBalance]

given JsonEncoder[ProfitAndLoss] =
  DeriveJsonEncoder.gen[ProfitAndLoss]

given JsonEncoder[BalanceSheet] =
  DeriveJsonEncoder.gen[BalanceSheet]

given JsonEncoder[GeneralLedgerLine] =
  DeriveJsonEncoder.gen[GeneralLedgerLine]

given JsonEncoder[GeneralLedgerAccount] =
  DeriveJsonEncoder.gen[GeneralLedgerAccount]

given JsonEncoder[GeneralLedger] =
  DeriveJsonEncoder.gen[GeneralLedger]

// ---- catalog ----
given JsonEncoder[Contact] = DeriveJsonEncoder.gen[Contact]
given JsonEncoder[TaxRate] = DeriveJsonEncoder.gen[TaxRate]
given JsonEncoder[Item]    = DeriveJsonEncoder.gen[Item]

// ---- documents, settlements, inventory ----
given JsonEncoder[DocumentLine]        = DeriveJsonEncoder.gen[DocumentLine]
given JsonEncoder[Document]            = DeriveJsonEncoder.gen[Document]
given JsonEncoder[DocumentDetails]     = DeriveJsonEncoder.gen[DocumentDetails]
given JsonEncoder[DocumentSummary]     = DeriveJsonEncoder.gen[DocumentSummary]
given JsonEncoder[Allocation]          = DeriveJsonEncoder.gen[Allocation]
given JsonEncoder[Settlement]          = DeriveJsonEncoder.gen[Settlement]
given JsonEncoder[SettlementDetails]   = DeriveJsonEncoder.gen[SettlementDetails]
given JsonEncoder[InventoryAdjustment] = DeriveJsonEncoder.gen[InventoryAdjustment]
given JsonEncoder[AgingBuckets]        = DeriveJsonEncoder.gen[AgingBuckets]
given JsonEncoder[AgingDocument]       = DeriveJsonEncoder.gen[AgingDocument]
given JsonEncoder[ContactAging]        = DeriveJsonEncoder.gen[ContactAging]
given JsonEncoder[Aging]               = DeriveJsonEncoder.gen[Aging]
given JsonEncoder[SalesTaxLine]        = DeriveJsonEncoder.gen[SalesTaxLine]
given JsonEncoder[SalesTax]            = DeriveJsonEncoder.gen[SalesTax]
given JsonEncoder[ItemValuation]       = DeriveJsonEncoder.gen[ItemValuation]

given JsonEncoder[InventoryValuation] =
  DeriveJsonEncoder.gen[InventoryValuation]

// ---- banking ----
given JsonEncoder[BankRuleCondition] = DeriveJsonEncoder.gen[BankRuleCondition]
given JsonEncoder[BankRule]          = DeriveJsonEncoder.gen[BankRule]
given JsonEncoder[BankTransaction]   = DeriveJsonEncoder.gen[BankTransaction]

private final case class FailedTransaction(id: BankTransactionId, error: String) derives JsonEncoder

given JsonEncoder[ImportResult] = {
  given JsonEncoder[(BankTransactionId, String)] =
    JsonEncoder[FailedTransaction].contramap(FailedTransaction(_, _))
  DeriveJsonEncoder.gen[ImportResult]
}

// ---- workflow & cash ----
given JsonEncoder[NewDocument] = DocumentPayload.codec.encoder

private final case class DraftFields(
    id: DraftId,
    kind: DocumentKind,
    contactId: ContactId,
    createdBy: Subject,
    createdAt: Instant,
    updatedAt: Instant
) derives JsonEncoder

// Without the document, which is answered next to it and not as text
given JsonEncoder[Draft] = JsonEncoder[DraftFields].contramap(d =>
  DraftFields(d.id, d.kind, d.contactId, d.createdBy, d.createdAt, d.updatedAt)
)

given JsonEncoder[DraftView]     = DeriveJsonEncoder.gen[DraftView]
given JsonEncoder[DocumentEvent] = DeriveJsonEncoder.gen[DocumentEvent]

private final case class RecurringDocumentFields(
    id: RecurringDocumentId,
    kind: DocumentKind,
    contactId: ContactId,
    every: Frequency,
    interval: Int,
    startDate: LocalDate,
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    issued: Int,
    active: Boolean,
    createdAt: Instant
) derives JsonEncoder

given JsonEncoder[RecurringDocument] = JsonEncoder[RecurringDocumentFields].contramap(r =>
  RecurringDocumentFields(
    r.id,
    r.kind,
    r.contactId,
    r.every,
    r.interval,
    r.startDate,
    r.endDate,
    r.maxOccurrences,
    r.nextIndex,
    r.active,
    r.createdAt
  )
)

given JsonEncoder[RecurringDocumentView] =
  DeriveJsonEncoder.gen[RecurringDocumentView]

private final case class FailedRecurringDocument(
    recurringDocumentId: RecurringDocumentId,
    error: String
) derives JsonEncoder

given JsonEncoder[RunReport] = {
  given JsonEncoder[(RecurringDocumentId, String)] =
    JsonEncoder[FailedRecurringDocument].contramap(FailedRecurringDocument(_, _))
  DeriveJsonEncoder.gen[RunReport]
}

given JsonEncoder[Reconciliation]     = DeriveJsonEncoder.gen[Reconciliation]
given JsonEncoder[ReconciliationLine] = DeriveJsonEncoder.gen[ReconciliationLine]
given JsonEncoder[ReconciliationView] = DeriveJsonEncoder.gen[ReconciliationView]
