package moneystack.http.accounting

import java.time.{Instant, LocalDate}

import zio.json.*

import moneystack.http.JsonBody
import moneystack.model.accounting.*
import moneystack.model.money.{CurrencyCode, Quantity}
import moneystack.model.text.{FreeText, Title}
import moneystack.model.EnumCodec
import moneystack.model.Frequency
import moneystack.service.accounting.{FinancialReports, TradeReports}
import resourceserver.model.jose.Subject
import io.github.iltotore.iron.zioJson.given

object AccountingJson {

  // ---- enums ----
  given JsonCodec[AccountType]   = EnumCodec(AccountType.render, AccountType.parse)
  given JsonCodec[Side]          = EnumCodec(Side.render, Side.parse)
  given JsonCodec[JournalSource] = EnumCodec(JournalSource.render, JournalSource.parse)
  given JsonCodec[ContactKind]   = EnumCodec(ContactKind.render, ContactKind.parse)
  given JsonCodec[ItemKind]      = EnumCodec(ItemKind.render, ItemKind.parse)
  given JsonCodec[DocumentKind]  = EnumCodec(DocumentKind.render, DocumentKind.parse)

  given JsonCodec[BankTransactionStatus] =
    EnumCodec(BankTransactionStatus.render, BankTransactionStatus.parse)

  given JsonCodec[BankRuleApplyTo]  = EnumCodec(BankRuleApplyTo.render, BankRuleApplyTo.parse)
  given JsonCodec[Conjunction]      = EnumCodec(Conjunction.render, Conjunction.parse)
  given JsonCodec[BankRuleField]    = EnumCodec(BankRuleField.render, BankRuleField.parse)
  given JsonCodec[BankRuleOperator] = EnumCodec(BankRuleOperator.render, BankRuleOperator.parse)
  given JsonEncoder[RootType]       = JsonEncoder.string.contramap(_.toString.toLowerCase)

  given JsonEncoder[DocumentStatus] = JsonEncoder.string.contramap {
    case DocumentStatus.Open          => "open"
    case DocumentStatus.PartiallyPaid => "partially_paid"
    case DocumentStatus.Paid          => "paid"
    case DocumentStatus.Void          => "void"
  }

  /**
    * Positive-only decimals; the refined types themselves only carry `Pure`.
    */
  given JsonDecoder[ExchangeRate] = JsonDecoder.scalaBigDecimal.mapOrFail(ExchangeRate.positive)
  given JsonDecoder[Quantity]     = JsonDecoder.scalaBigDecimal.mapOrFail(Quantity.positive)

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

  given JsonEncoder[FinancialReports.ReportLine] =
    DeriveJsonEncoder.gen[FinancialReports.ReportLine]

  given JsonEncoder[FinancialReports.ReportSection] =
    DeriveJsonEncoder.gen[FinancialReports.ReportSection]

  given JsonEncoder[FinancialReports.TrialBalanceLine] =
    DeriveJsonEncoder.gen[FinancialReports.TrialBalanceLine]

  given JsonEncoder[FinancialReports.TrialBalance] =
    DeriveJsonEncoder.gen[FinancialReports.TrialBalance]

  given JsonEncoder[FinancialReports.ProfitAndLoss] =
    DeriveJsonEncoder.gen[FinancialReports.ProfitAndLoss]

  given JsonEncoder[FinancialReports.BalanceSheet] =
    DeriveJsonEncoder.gen[FinancialReports.BalanceSheet]

  given JsonEncoder[FinancialReports.GeneralLedgerLine] =
    DeriveJsonEncoder.gen[FinancialReports.GeneralLedgerLine]

  given JsonEncoder[FinancialReports.GeneralLedgerAccount] =
    DeriveJsonEncoder.gen[FinancialReports.GeneralLedgerAccount]

  given JsonEncoder[FinancialReports.GeneralLedger] =
    DeriveJsonEncoder.gen[FinancialReports.GeneralLedger]

  // ---- catalog ----
  given JsonEncoder[Contact] = DeriveJsonEncoder.gen[Contact]
  given JsonEncoder[TaxRate] = DeriveJsonEncoder.gen[TaxRate]
  given JsonEncoder[Item]    = DeriveJsonEncoder.gen[Item]

  // ---- documents, settlements, inventory ----
  given JsonEncoder[DocumentLine]             = DeriveJsonEncoder.gen[DocumentLine]
  given JsonEncoder[Document]                 = DeriveJsonEncoder.gen[Document]
  given JsonEncoder[DocumentDetails]          = DeriveJsonEncoder.gen[DocumentDetails]
  given JsonEncoder[TradeApi.DocumentSummary] = DeriveJsonEncoder.gen[TradeApi.DocumentSummary]
  given JsonEncoder[Allocation]               = DeriveJsonEncoder.gen[Allocation]
  given JsonEncoder[Settlement]               = DeriveJsonEncoder.gen[Settlement]
  given JsonEncoder[SettlementDetails]        = DeriveJsonEncoder.gen[SettlementDetails]
  given JsonEncoder[InventoryAdjustment]      = DeriveJsonEncoder.gen[InventoryAdjustment]

  given JsonEncoder[TradeReports.AgingBuckets]  = DeriveJsonEncoder.gen[TradeReports.AgingBuckets]
  given JsonEncoder[TradeReports.AgingDocument] = DeriveJsonEncoder.gen[TradeReports.AgingDocument]
  given JsonEncoder[TradeReports.ContactAging]  = DeriveJsonEncoder.gen[TradeReports.ContactAging]
  given JsonEncoder[TradeReports.Aging]         = DeriveJsonEncoder.gen[TradeReports.Aging]
  given JsonEncoder[TradeReports.SalesTaxLine]  = DeriveJsonEncoder.gen[TradeReports.SalesTaxLine]
  given JsonEncoder[TradeReports.SalesTax]      = DeriveJsonEncoder.gen[TradeReports.SalesTax]
  given JsonEncoder[TradeReports.ItemValuation] = DeriveJsonEncoder.gen[TradeReports.ItemValuation]

  given JsonEncoder[TradeReports.InventoryValuation] =
    DeriveJsonEncoder.gen[TradeReports.InventoryValuation]

  // ---- banking ----
  given JsonCodec[BankRuleCondition] = DeriveJsonCodec.gen[BankRuleCondition]
  given JsonEncoder[BankRule]        = DeriveJsonEncoder.gen[BankRule]
  given JsonEncoder[BankTransaction] = DeriveJsonEncoder.gen[BankTransaction]

  private final case class FailedTransaction(id: BankTransactionId, error: String)
      derives JsonEncoder

  given JsonEncoder[BankingApi.ImportResult] = {
    given JsonEncoder[(BankTransactionId, String)] =
      JsonEncoder[FailedTransaction].contramap(FailedTransaction(_, _))
    DeriveJsonEncoder.gen[BankingApi.ImportResult]
  }

  // ---- request bodies ----
  final case class CreateLedgerAccountBody(
      code: AccountCode,
      name: Title,
      accountType: AccountType,
      currency: Option[CurrencyCode],
      parentId: Option[LedgerAccountId]
  )

  given JsonDecoder[CreateLedgerAccountBody] = DeriveJsonDecoder.gen[CreateLedgerAccountBody]

  final case class DateBody(date: LocalDate)
  given JsonDecoder[DateBody] = DeriveJsonDecoder.gen[DateBody]

  given JsonDecoder[JournalLine] = DeriveJsonDecoder.gen[JournalLine]

  final case class PostJournalBody(
      date: LocalDate,
      reference: Option[JournalRef],
      memo: Option[FreeText],
      currency: CurrencyCode,
      exchangeRate: Option[ExchangeRate],
      lines: List[JournalLine]
  )

  given JsonDecoder[PostJournalBody] = DeriveJsonDecoder.gen[PostJournalBody]

  final case class SetRateBody(currency: CurrencyCode, date: LocalDate, rate: ExchangeRate)
  given JsonDecoder[SetRateBody] = DeriveJsonDecoder.gen[SetRateBody]

  final case class SetLockBody(
      lockThrough: LocalDate,
      unlockFrom: Option[LocalDate],
      unlockTo: Option[LocalDate],
      reason: FreeText
  )

  given JsonDecoder[SetLockBody] = DeriveJsonDecoder.gen[SetLockBody]

  given JsonDecoder[CatalogApi.NewContact] = DeriveJsonDecoder.gen[CatalogApi.NewContact]
  given JsonDecoder[CatalogApi.NewTaxRate] = DeriveJsonDecoder.gen[CatalogApi.NewTaxRate]
  given JsonDecoder[CatalogApi.NewItem]    = DeriveJsonDecoder.gen[CatalogApi.NewItem]

  given JsonDecoder[TradeApi.NewDocument]   = WorkflowApi.Payload.codec.decoder
  given JsonDecoder[TradeApi.NewAllocation] = DeriveJsonDecoder.gen[TradeApi.NewAllocation]
  given JsonDecoder[TradeApi.NewSettlement] = DeriveJsonDecoder.gen[TradeApi.NewSettlement]
  given JsonDecoder[TradeApi.NewAdjustment] = DeriveJsonDecoder.gen[TradeApi.NewAdjustment]

  given JsonDecoder[BankingApi.NewBankRule] = DeriveJsonDecoder.gen[BankingApi.NewBankRule]

  given JsonDecoder[BankingApi.NewBankTransaction] =
    DeriveJsonDecoder.gen[BankingApi.NewBankTransaction]

  final case class CategorizeBody(accountId: LedgerAccountId, contactId: Option[ContactId])
  given JsonDecoder[CategorizeBody] = DeriveJsonDecoder.gen[CategorizeBody]

  // ---- workflow & cash ----
  given JsonCodec[Frequency]         = EnumCodec(Frequency.render, Frequency.parse)
  given JsonCodec[DocumentEventKind] = EnumCodec(DocumentEventKind.render, DocumentEventKind.parse)

  given JsonCodec[ReconciliationStatus] =
    EnumCodec(ReconciliationStatus.render, ReconciliationStatus.parse)

  given JsonEncoder[TradeApi.NewDocument] = WorkflowApi.Payload.codec.encoder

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

  given JsonEncoder[WorkflowApi.DraftView] = DeriveJsonEncoder.gen[WorkflowApi.DraftView]
  given JsonEncoder[DocumentEvent]         = DeriveJsonEncoder.gen[DocumentEvent]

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

  given JsonEncoder[WorkflowApi.RecurringDocumentView] =
    DeriveJsonEncoder.gen[WorkflowApi.RecurringDocumentView]

  private final case class FailedRecurringDocument(
      recurringDocumentId: RecurringDocumentId,
      error: String
  ) derives JsonEncoder

  given JsonEncoder[WorkflowApi.RunReport] = {
    given JsonEncoder[(RecurringDocumentId, String)] =
      JsonEncoder[FailedRecurringDocument].contramap(FailedRecurringDocument(_, _))
    DeriveJsonEncoder.gen[WorkflowApi.RunReport]
  }

  given JsonEncoder[Reconciliation]     = DeriveJsonEncoder.gen[Reconciliation]
  given JsonEncoder[ReconciliationLine] = DeriveJsonEncoder.gen[ReconciliationLine]
  given JsonEncoder[ReconciliationView] = DeriveJsonEncoder.gen[ReconciliationView]

  given JsonDecoder[WorkflowApi.NewRecurringDocument] =
    DeriveJsonDecoder.gen[WorkflowApi.NewRecurringDocument]

  given JsonDecoder[CashApi.NewMovement]       = DeriveJsonDecoder.gen[CashApi.NewMovement]
  given JsonDecoder[CashApi.NewTransfer]       = DeriveJsonDecoder.gen[CashApi.NewTransfer]
  given JsonDecoder[CashApi.NewReconciliation] = DeriveJsonDecoder.gen[CashApi.NewReconciliation]

  final case class NoteBody(note: Option[FreeText])
  given JsonDecoder[NoteBody] = DeriveJsonDecoder.gen[NoteBody]

  final case class LineRef(entryId: JournalEntryId, lineNo: Int)
  given JsonDecoder[LineRef] = DeriveJsonDecoder.gen[LineRef]
  final case class ClearBody(lines: List[LineRef], cleared: Boolean)
  given JsonDecoder[ClearBody] = DeriveJsonDecoder.gen[ClearBody]

}
