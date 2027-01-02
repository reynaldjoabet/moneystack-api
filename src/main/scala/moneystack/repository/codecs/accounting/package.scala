package moneystack.repository.codecs.accounting

import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import moneystack.model.accounting.*
import moneystack.model.JsonCodecs
import moneystack.repository.codecs.{checked, enumOf, rowsAsJson, uuidArrayOf, uuidOf, given}
import com.augustnagro.magnum.pg.SqlArrayCodec
import com.augustnagro.magnum.DbCodec

// Magnum codecs for the accounting tables. Rows are read by position, in the order of each class's
// fields; the conditions of a bank rule, which live in a table of their own, are read as JSON.

// ---- identifiers ----
given ledgerAccountId: DbCodec[LedgerAccountId] =
  uuidOf(LedgerAccountId.assume, _.value)

given journalEntryId: DbCodec[JournalEntryId] =
  uuidOf(JournalEntryId.assume, _.value)

given journalEntryIds: SqlArrayCodec[JournalEntryId] =
  uuidArrayOf(JournalEntryId.assume, _.value)

given contactId: DbCodec[ContactId]       = uuidOf(ContactId.assume, _.value)
given taxRateId: DbCodec[TaxRateId]       = uuidOf(TaxRateId.assume, _.value)
given itemId: DbCodec[ItemId]             = uuidOf(ItemId.assume, _.value)
given itemIds: SqlArrayCodec[ItemId]      = uuidArrayOf(ItemId.assume, _.value)
given adjustmentId: DbCodec[AdjustmentId] = uuidOf(AdjustmentId.assume, _.value)
given documentId: DbCodec[DocumentId]     = uuidOf(DocumentId.assume, _.value)
given settlementId: DbCodec[SettlementId] = uuidOf(SettlementId.assume, _.value)

given bankTransactionId: DbCodec[BankTransactionId] =
  uuidOf(BankTransactionId.assume, _.value)

given bankTransactionIds: SqlArrayCodec[BankTransactionId] =
  uuidArrayOf(BankTransactionId.assume, _.value)

given bankRuleId: DbCodec[BankRuleId] = uuidOf(BankRuleId.assume, _.value)
given draftId: DbCodec[DraftId]       = uuidOf(DraftId.assume, _.value)

given recurringDocumentId: DbCodec[RecurringDocumentId] =
  uuidOf(RecurringDocumentId.assume, _.value)

given reconciliationId: DbCodec[ReconciliationId] =
  uuidOf(ReconciliationId.assume, _.value)

// ---- accounting scalars ----
given accountCode: DbCodec[AccountCode] =
  checked(DbCodec[String], AccountCode.either, _.value)

given journalRef: DbCodec[JournalRef] =
  checked(DbCodec[String], JournalRef.either, identity)

given taxCode: DbCodec[TaxCode] = checked(DbCodec[String], TaxCode.either, _.value)
given sku: DbCodec[Sku]         = checked(DbCodec[String], Sku.either, _.value)

given exchangeRate: DbCodec[ExchangeRate] =
  checked(DbCodec[BigDecimal], ExchangeRate.positive, _.value)

// ---- enums ----
given accountType: DbCodec[AccountType] =
  enumOf(AccountType.parse, AccountType.render)

given side: DbCodec[Side] = enumOf(Side.parse, Side.render)

given journalSource: DbCodec[JournalSource] =
  enumOf(JournalSource.parse, JournalSource.render)

given contactKind: DbCodec[ContactKind] =
  enumOf(ContactKind.parse, ContactKind.render)

given itemKind: DbCodec[ItemKind] = enumOf(ItemKind.parse, ItemKind.render)

given documentKind: DbCodec[DocumentKind] =
  enumOf(DocumentKind.parse, DocumentKind.render)

given bankTransactionStatus: DbCodec[BankTransactionStatus] =
  enumOf(BankTransactionStatus.parse, BankTransactionStatus.render)

given bankRuleApplyTo: DbCodec[BankRuleApplyTo] =
  enumOf(BankRuleApplyTo.parse, BankRuleApplyTo.render)

given conjunction: DbCodec[Conjunction] =
  enumOf(Conjunction.parse, Conjunction.render)

given bankRuleField: DbCodec[BankRuleField] =
  enumOf(BankRuleField.parse, BankRuleField.render)

given bankRuleOperator: DbCodec[BankRuleOperator] =
  enumOf(BankRuleOperator.parse, BankRuleOperator.render)

given eventKind: DbCodec[DocumentEventKind] =
  enumOf(DocumentEventKind.parse, DocumentEventKind.render)

given reconStatus: DbCodec[ReconciliationStatus] =
  enumOf(ReconciliationStatus.parse, ReconciliationStatus.render)

// ---- rows ----
given ledgerAccount: DbCodec[LedgerAccount]               = DbCodec.derived
given journalHeader: DbCodec[JournalHeader]               = DbCodec.derived
given postedJournalLine: DbCodec[PostedJournalLine]       = DbCodec.derived
given fxRate: DbCodec[FxRate]                             = DbCodec.derived
given accountTotals: DbCodec[AccountTotals]               = DbCodec.derived
given generalLedgerPosting: DbCodec[GeneralLedgerPosting] = DbCodec.derived
given ledgerLock: DbCodec[LedgerLock]                     = DbCodec.derived
given contact: DbCodec[Contact]                           = DbCodec.derived
given taxRate: DbCodec[TaxRate]                           = DbCodec.derived
given item: DbCodec[Item]                                 = DbCodec.derived
given stock: DbCodec[Stock]                               = DbCodec.derived
given inventoryMove: DbCodec[InventoryMove]               = DbCodec.derived
given inventoryAdjustment: DbCodec[InventoryAdjustment]   = DbCodec.derived
given document: DbCodec[Document]                         = DbCodec.derived
given documentLine: DbCodec[DocumentLine]                 = DbCodec.derived
given settlement: DbCodec[Settlement]                     = DbCodec.derived
given allocation: DbCodec[Allocation]                     = DbCodec.derived
given openItem: DbCodec[OpenItem]                         = DbCodec.derived
given taxActivity: DbCodec[TaxActivity]                   = DbCodec.derived
given bankTransaction: DbCodec[BankTransaction]           = DbCodec.derived
given bankRuleCondition: DbCodec[BankRuleCondition]       = DbCodec.derived
given draft: DbCodec[Draft]                               = DbCodec.derived
given documentEvent: DbCodec[DocumentEvent]               = DbCodec.derived
given recurringDocument: DbCodec[RecurringDocument]       = DbCodec.derived
given reconciliation: DbCodec[Reconciliation]             = DbCodec.derived
given accountLine: DbCodec[AccountLine]                   = DbCodec.derived

given bankRuleConditions: DbCodec[List[BankRuleCondition]] = {
  // Without these, the macro would take the names of the cases, which are not those in the database
  given JsonValueCodec[BankRuleField] =
    JsonCodecs.text(BankRuleField.parse, BankRuleField.render)
  given JsonValueCodec[BankRuleOperator] =
    JsonCodecs.text(BankRuleOperator.parse, BankRuleOperator.render)
  rowsAsJson(JsonCodecs.stored[List[BankRuleCondition]])
}

given bankRule: DbCodec[BankRule] = DbCodec.derived
