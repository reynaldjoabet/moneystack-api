package moneystack.repository.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.accounting.*
import moneystack.model.text.{FreeText, Title}
import moneystack.model.Frequency
import moneystack.repository.ColumnCodecs
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.pg.SqlArrayCodec
import com.augustnagro.magnum.DbCodec

/**
  * Magnum codecs for the accounting tables. Rows are read by position, in the order of each class's
  * fields; a bank rule is read without its conditions, which live in a table of their own.
  */
object AccountingColumnCodecs {

  export ColumnCodecs.given
  export com.augustnagro.magnum.pg.PgCodec.given

  // ---- identifiers ----
  given ledgerAccountId: DbCodec[LedgerAccountId] =
    ColumnCodecs.uuidOf(LedgerAccountId.assume, _.value)

  given journalEntryId: DbCodec[JournalEntryId] =
    ColumnCodecs.uuidOf(JournalEntryId.assume, _.value)

  given journalEntryIds: SqlArrayCodec[JournalEntryId] =
    ColumnCodecs.uuidArrayOf(JournalEntryId.assume, _.value)

  given contactId: DbCodec[ContactId]       = ColumnCodecs.uuidOf(ContactId.assume, _.value)
  given taxRateId: DbCodec[TaxRateId]       = ColumnCodecs.uuidOf(TaxRateId.assume, _.value)
  given itemId: DbCodec[ItemId]             = ColumnCodecs.uuidOf(ItemId.assume, _.value)
  given itemIds: SqlArrayCodec[ItemId]      = ColumnCodecs.uuidArrayOf(ItemId.assume, _.value)
  given adjustmentId: DbCodec[AdjustmentId] = ColumnCodecs.uuidOf(AdjustmentId.assume, _.value)
  given documentId: DbCodec[DocumentId]     = ColumnCodecs.uuidOf(DocumentId.assume, _.value)
  given settlementId: DbCodec[SettlementId] = ColumnCodecs.uuidOf(SettlementId.assume, _.value)

  given bankTransactionId: DbCodec[BankTransactionId] =
    ColumnCodecs.uuidOf(BankTransactionId.assume, _.value)

  given bankTransactionIds: SqlArrayCodec[BankTransactionId] =
    ColumnCodecs.uuidArrayOf(BankTransactionId.assume, _.value)

  given bankRuleId: DbCodec[BankRuleId] = ColumnCodecs.uuidOf(BankRuleId.assume, _.value)
  given draftId: DbCodec[DraftId]       = ColumnCodecs.uuidOf(DraftId.assume, _.value)

  given recurringDocumentId: DbCodec[RecurringDocumentId] =
    ColumnCodecs.uuidOf(RecurringDocumentId.assume, _.value)

  given reconciliationId: DbCodec[ReconciliationId] =
    ColumnCodecs.uuidOf(ReconciliationId.assume, _.value)

  // ---- accounting scalars ----
  given accountCode: DbCodec[AccountCode] =
    ColumnCodecs.checked(DbCodec[String], AccountCode.either, _.value)

  given journalRef: DbCodec[JournalRef] =
    ColumnCodecs.checked(DbCodec[String], JournalRef.either, identity)

  given taxCode: DbCodec[TaxCode] = ColumnCodecs.checked(DbCodec[String], TaxCode.either, _.value)
  given sku: DbCodec[Sku]         = ColumnCodecs.checked(DbCodec[String], Sku.either, _.value)

  given exchangeRate: DbCodec[ExchangeRate] =
    ColumnCodecs.checked(DbCodec[BigDecimal], ExchangeRate.positive, _.value)

  // ---- enums ----
  given accountType: DbCodec[AccountType] =
    ColumnCodecs.enumOf(AccountType.parse, AccountType.render)

  given side: DbCodec[Side] = ColumnCodecs.enumOf(Side.parse, Side.render)

  given journalSource: DbCodec[JournalSource] =
    ColumnCodecs.enumOf(JournalSource.parse, JournalSource.render)

  given contactKind: DbCodec[ContactKind] =
    ColumnCodecs.enumOf(ContactKind.parse, ContactKind.render)

  given itemKind: DbCodec[ItemKind] = ColumnCodecs.enumOf(ItemKind.parse, ItemKind.render)

  given documentKind: DbCodec[DocumentKind] =
    ColumnCodecs.enumOf(DocumentKind.parse, DocumentKind.render)

  given bankTransactionStatus: DbCodec[BankTransactionStatus] =
    ColumnCodecs.enumOf(BankTransactionStatus.parse, BankTransactionStatus.render)

  given bankRuleApplyTo: DbCodec[BankRuleApplyTo] =
    ColumnCodecs.enumOf(BankRuleApplyTo.parse, BankRuleApplyTo.render)

  given conjunction: DbCodec[Conjunction] =
    ColumnCodecs.enumOf(Conjunction.parse, Conjunction.render)

  given bankRuleField: DbCodec[BankRuleField] =
    ColumnCodecs.enumOf(BankRuleField.parse, BankRuleField.render)

  given bankRuleOperator: DbCodec[BankRuleOperator] =
    ColumnCodecs.enumOf(BankRuleOperator.parse, BankRuleOperator.render)

  given eventKind: DbCodec[DocumentEventKind] =
    ColumnCodecs.enumOf(DocumentEventKind.parse, DocumentEventKind.render)

  given frequency: DbCodec[Frequency] = ColumnCodecs.enumOf(Frequency.parse, Frequency.render)

  given reconStatus: DbCodec[ReconciliationStatus] =
    ColumnCodecs.enumOf(ReconciliationStatus.parse, ReconciliationStatus.render)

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

  /**
    * The single `ledger_lock` row, whose columns are all NULL while the books are open.
    */
  final case class LedgerLockRow(
      lockThrough: Option[LocalDate],
      unlockFrom: Option[LocalDate],
      unlockTo: Option[LocalDate],
      reason: Option[FreeText],
      updatedBy: Option[Subject],
      updatedAt: Option[Instant]
  ) derives DbCodec {

    def toLock: Option[LedgerLock] =
      for {
        through <- lockThrough
        why     <- reason
        by      <- updatedBy
        at      <- updatedAt
      } yield LedgerLock(through, unlockFrom, unlockTo, why, by, at)

  }

  /**
    * A bank rule as stored: its conditions are in `bank_rule_conditions`.
    */
  final case class BankRuleRow(
      id: BankRuleId,
      name: Title,
      priority: Int,
      applyTo: BankRuleApplyTo,
      conjunction: Conjunction,
      accountId: LedgerAccountId,
      contactId: Option[ContactId],
      autoCategorize: Boolean,
      active: Boolean,
      createdAt: Instant
  ) derives DbCodec {

    def toRule(bankRuleConditions: List[BankRuleCondition]): BankRule =
      BankRule(
        id,
        name,
        priority,
        applyTo,
        conjunction,
        bankRuleConditions,
        accountId,
        contactId,
        autoCategorize,
        active,
        createdAt
      )

  }

  object BankRuleRow {

    def of(bankRule: BankRule): BankRuleRow =
      BankRuleRow(
        bankRule.id,
        bankRule.name,
        bankRule.priority,
        bankRule.applyTo,
        bankRule.conjunction,
        bankRule.accountId,
        bankRule.contactId,
        bankRule.autoCategorize,
        bankRule.active,
        bankRule.createdAt
      )

  }

}
