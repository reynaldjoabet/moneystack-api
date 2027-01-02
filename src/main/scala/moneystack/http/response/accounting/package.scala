package moneystack.http.response.accounting

import java.time.{Instant, LocalDate}

import moneystack.http.request.accounting.SaveDocumentRequest
import moneystack.http.response.ResponseEncoder
import moneystack.http.response.ResponseEncoder.keyed
import moneystack.model.{FreeText, Frequency}
import moneystack.model.accounting.*
import moneystack.model.money.CurrencyCode
import resourceserver.model.jose.Subject
import io.github.iltotore.iron.jsoniter.given

given ResponseEncoder[AccountType]           = ResponseEncoder.string(AccountType.render)
given ResponseEncoder[BankRuleApplyTo]       = ResponseEncoder.string(BankRuleApplyTo.render)
given ResponseEncoder[BankRuleField]         = ResponseEncoder.string(BankRuleField.render)
given ResponseEncoder[BankRuleOperator]      = ResponseEncoder.string(BankRuleOperator.render)
given ResponseEncoder[BankTransactionStatus] = ResponseEncoder.string(BankTransactionStatus.render)
given ResponseEncoder[Conjunction]           = ResponseEncoder.string(Conjunction.render)
given ResponseEncoder[ContactKind]           = ResponseEncoder.string(ContactKind.render)
given ResponseEncoder[DocumentEventKind]     = ResponseEncoder.string(DocumentEventKind.render)
given ResponseEncoder[DocumentKind]          = ResponseEncoder.string(DocumentKind.render)
given ResponseEncoder[ItemKind]              = ResponseEncoder.string(ItemKind.render)
given ResponseEncoder[JournalSource]         = ResponseEncoder.string(JournalSource.render)
given ResponseEncoder[ReconciliationStatus]  = ResponseEncoder.string(ReconciliationStatus.render)
given ResponseEncoder[Side]                  = ResponseEncoder.string(Side.render)

given ResponseEncoder[RootType] = ResponseEncoder.string(_.toString.toLowerCase)

given ResponseEncoder[DocumentStatus] = ResponseEncoder.string {
  case DocumentStatus.Open          => "open"
  case DocumentStatus.PartiallyPaid => "partially_paid"
  case DocumentStatus.Paid          => "paid"
  case DocumentStatus.Void          => "void"
}

// ---- ledger ----
given ResponseEncoder[LedgerAccount]     = ResponseEncoder.derived[LedgerAccount]
given ResponseEncoder[PostedJournalLine] = ResponseEncoder.derived[PostedJournalLine]
given ResponseEncoder[JournalHeader]     = ResponseEncoder.derived[JournalHeader]

private final case class EntryFields(
    id: JournalEntryId,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    currency: CurrencyCode,
    exchangeRate: ExchangeRate,
    source: JournalSource,
    sourceId: Option[java.util.UUID],
    createdBy: Option[Subject],
    createdAt: Instant,
    lines: List[PostedJournalLine]
) derives ResponseEncoder

given ResponseEncoder[JournalEntry] = ResponseEncoder[EntryFields].contramap { e =>
  val h = e.header
  EntryFields(
    h.id,
    h.date,
    h.reference,
    h.memo,
    h.currency,
    h.exchangeRate,
    h.source,
    h.sourceId,
    h.createdBy,
    h.createdAt,
    e.lines
  )
}

given ResponseEncoder[FxRate]     = ResponseEncoder.derived[FxRate]
given ResponseEncoder[LedgerLock] = ResponseEncoder.derived[LedgerLock]

given ResponseEncoder[ReportLine] =
  ResponseEncoder.derived[ReportLine]

given ResponseEncoder[ReportSection] =
  ResponseEncoder.derived[ReportSection]

given ResponseEncoder[TrialBalanceLine] =
  ResponseEncoder.derived[TrialBalanceLine]

given ResponseEncoder[TrialBalance] =
  ResponseEncoder.derived[TrialBalance]

given ResponseEncoder[ProfitAndLoss] =
  ResponseEncoder.derived[ProfitAndLoss]

given ResponseEncoder[BalanceSheet] =
  ResponseEncoder.derived[BalanceSheet]

given ResponseEncoder[GeneralLedgerLine] =
  ResponseEncoder.derived[GeneralLedgerLine]

given ResponseEncoder[GeneralLedgerAccount] =
  ResponseEncoder.derived[GeneralLedgerAccount]

given ResponseEncoder[GeneralLedger] =
  ResponseEncoder.derived[GeneralLedger]

// ---- catalog ----
given ResponseEncoder[Contact] = ResponseEncoder.derived[Contact]
given ResponseEncoder[TaxRate] = ResponseEncoder.derived[TaxRate]
given ResponseEncoder[Item]    = ResponseEncoder.derived[Item]

// ---- documents, settlements, inventory ----
given ResponseEncoder[DocumentLine]        = ResponseEncoder.derived[DocumentLine]
given ResponseEncoder[Document]            = ResponseEncoder.derived[Document]
given ResponseEncoder[DocumentDetails]     = ResponseEncoder.derived[DocumentDetails]
given ResponseEncoder[DocumentSummary]     = ResponseEncoder.derived[DocumentSummary]
given ResponseEncoder[Allocation]          = ResponseEncoder.derived[Allocation]
given ResponseEncoder[Settlement]          = ResponseEncoder.derived[Settlement]
given ResponseEncoder[SettlementDetails]   = ResponseEncoder.derived[SettlementDetails]
given ResponseEncoder[InventoryAdjustment] = ResponseEncoder.derived[InventoryAdjustment]
given ResponseEncoder[AgingBuckets]        = ResponseEncoder.derived[AgingBuckets]
given ResponseEncoder[AgingDocument]       = ResponseEncoder.derived[AgingDocument]
given ResponseEncoder[ContactAging]        = ResponseEncoder.derived[ContactAging]
given ResponseEncoder[Aging]               = ResponseEncoder.derived[Aging]
given ResponseEncoder[SalesTaxLine]        = ResponseEncoder.derived[SalesTaxLine]
given ResponseEncoder[SalesTax]            = ResponseEncoder.derived[SalesTax]
given ResponseEncoder[ItemValuation]       = ResponseEncoder.derived[ItemValuation]

given ResponseEncoder[InventoryValuation] =
  ResponseEncoder.derived[InventoryValuation]

// ---- banking ----
given ResponseEncoder[BankRuleCondition] = ResponseEncoder.derived[BankRuleCondition]
given ResponseEncoder[BankRule]          = ResponseEncoder.derived[BankRule]
given ResponseEncoder[BankTransaction]   = ResponseEncoder.derived[BankTransaction]

private final case class FailedTransaction(id: BankTransactionId, error: String)
    derives ResponseEncoder

given ResponseEncoder[BankTransactionImportReport] = {
  given ResponseEncoder[(BankTransactionId, String)] =
    ResponseEncoder[FailedTransaction].contramap(FailedTransaction(_, _))
  ResponseEncoder.derived[BankTransactionImportReport]
}

// ---- workflow & cash ----
given ResponseEncoder[SaveDocumentRequest] = ResponseEncoder.derived[SaveDocumentRequest]

private final case class DraftFields(
    id: DraftId,
    kind: DocumentKind,
    contactId: ContactId,
    createdBy: Subject,
    createdAt: Instant,
    updatedAt: Instant
) derives ResponseEncoder

// Without the document, which is answered next to it and not as text
given ResponseEncoder[Draft] = ResponseEncoder[DraftFields].contramap(d =>
  DraftFields(d.id, d.kind, d.contactId, d.createdBy, d.createdAt, d.updatedAt)
)

given ResponseEncoder[DraftResponse] = ResponseEncoder.derived[DraftResponse]
given ResponseEncoder[DocumentEvent] = ResponseEncoder.derived[DocumentEvent]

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
) derives ResponseEncoder

given ResponseEncoder[RecurringDocument] = ResponseEncoder[RecurringDocumentFields].contramap(r =>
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

given ResponseEncoder[RecurringDocumentResponse] =
  ResponseEncoder.derived[RecurringDocumentResponse]

private final case class FailedRecurringDocument(
    recurringDocumentId: RecurringDocumentId,
    error: String
) derives ResponseEncoder

given ResponseEncoder[RecurringDocumentRunReport] = {
  given ResponseEncoder[(RecurringDocumentId, String)] =
    ResponseEncoder[FailedRecurringDocument].contramap(FailedRecurringDocument(_, _))
  ResponseEncoder.derived[RecurringDocumentRunReport]
}

given ResponseEncoder[Reconciliation]     = ResponseEncoder.derived[Reconciliation]
given ResponseEncoder[ReconciliationLine] = ResponseEncoder.derived[ReconciliationLine]
given ResponseEncoder[ReconciliationView] = ResponseEncoder.derived[ReconciliationView]
