package moneystack.repository.budget

import java.time.{Instant, LocalDate}

import zio.json.JsonCodec

import moneystack.model.budget.*
import moneystack.model.money.{CurrencyCode, FxQuote}
import moneystack.model.text.{FreeText, Title}
import moneystack.model.Frequency
import moneystack.repository.ColumnCodecs
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.pg.SqlArrayCodec
import com.augustnagro.magnum.DbCodec

/**
  * Magnum codecs for the budget tables. Rows are read by position, in the order of each class's
  * fields; a transaction and a budget are read without their splits and limits, which live in
  * tables of their own.
  */
object BudgetColumnCodecs {

  export ColumnCodecs.given
  export com.augustnagro.magnum.pg.PgCodec.given

  given budgetAccountId: DbCodec[BudgetAccountId] =
    ColumnCodecs.uuidOf(BudgetAccountId.assume, _.value)

  given categoryId: DbCodec[CategoryId]       = ColumnCodecs.uuidOf(CategoryId.assume, _.value)
  given payeeId: DbCodec[PayeeId]             = ColumnCodecs.uuidOf(PayeeId.assume, _.value)
  given payeeIds: SqlArrayCodec[PayeeId]      = ColumnCodecs.uuidArrayOf(PayeeId.assume, _.value)
  given tagId: DbCodec[TagId]                 = ColumnCodecs.uuidOf(TagId.assume, _.value)
  given transactionId: DbCodec[TransactionId] = ColumnCodecs.uuidOf(TransactionId.assume, _.value)
  given budgetId: DbCodec[BudgetId]           = ColumnCodecs.uuidOf(BudgetId.assume, _.value)

  given recurringTransactionId: DbCodec[RecurringTransactionId] =
    ColumnCodecs.uuidOf(RecurringTransactionId.assume, _.value)

  given rejectedRecurringTransactionId: DbCodec[RejectedRecurringTransactionId] =
    ColumnCodecs.uuidOf(RejectedRecurringTransactionId.assume, _.value)

  given objectiveId: DbCodec[ObjectiveId] = ColumnCodecs.uuidOf(ObjectiveId.assume, _.value)

  given transactionTemplateId: DbCodec[TransactionTemplateId] =
    ColumnCodecs.uuidOf(TransactionTemplateId.assume, _.value)

  given ruleId: DbCodec[RuleId]     = ColumnCodecs.uuidOf(RuleId.assume, _.value)
  given importId: DbCodec[ImportId] = ColumnCodecs.uuidOf(ImportId.assume, _.value)

  given budgetAccountIds: SqlArrayCodec[BudgetAccountId] =
    ColumnCodecs.uuidArrayOf(BudgetAccountId.assume, _.value)

  given categoryIds: SqlArrayCodec[CategoryId] =
    ColumnCodecs.uuidArrayOf(CategoryId.assume, _.value)

  given tagIds: SqlArrayCodec[TagId]       = ColumnCodecs.uuidArrayOf(TagId.assume, _.value)
  given budgetIds: SqlArrayCodec[BudgetId] = ColumnCodecs.uuidArrayOf(BudgetId.assume, _.value)

  given recurringTransactionIds: SqlArrayCodec[RecurringTransactionId] =
    ColumnCodecs.uuidArrayOf(RecurringTransactionId.assume, _.value)

  given transactionIds: SqlArrayCodec[TransactionId] =
    ColumnCodecs.uuidArrayOf(TransactionId.assume, _.value)

  given budgetAccountKind: DbCodec[BudgetAccountKind] =
    ColumnCodecs.enumOf(BudgetAccountKind.parse, BudgetAccountKind.render)

  given categoryKind: DbCodec[CategoryKind] =
    ColumnCodecs.enumOf(CategoryKind.parse, CategoryKind.render)

  given transactionKind: DbCodec[TransactionKind] =
    ColumnCodecs.enumOf(TransactionKind.parse, TransactionKind.render)

  given categorySource: DbCodec[CategorySource] =
    ColumnCodecs.enumOf(CategorySource.parse, CategorySource.render)

  given recurrence: DbCodec[Recurrence] = ColumnCodecs.enumOf(Recurrence.parse, Recurrence.render)

  // Encrypted tokens. Otherwise Magnum takes the bytes for a list of numbers
  given bytes: DbCodec[Array[Byte]] = DbCodec.ByteArrayCodec

  given bankConnectionId: DbCodec[BankConnectionId] =
    ColumnCodecs.uuidOf(BankConnectionId.assume, _.value)

  given bankConnectionIds: SqlArrayCodec[BankConnectionId] =
    ColumnCodecs.uuidArrayOf(BankConnectionId.assume, _.value)

  given connectedBankAccountId: DbCodec[ConnectedBankAccountId] =
    ColumnCodecs.uuidOf(ConnectedBankAccountId.assume, _.value)

  given providerAccountId: DbCodec[ProviderAccountId] =
    ColumnCodecs.checked(DbCodec[String], ProviderAccountId.either, _.value)

  given providerTransactionId: DbCodec[ProviderTransactionId] =
    ColumnCodecs.checked(DbCodec[String], ProviderTransactionId.either, _.value)

  given bankProvider: DbCodec[BankProvider] =
    ColumnCodecs.enumOf(BankProvider.parse, BankProvider.render)

  given bankConnectionProblem: DbCodec[BankConnectionProblem] =
    ColumnCodecs.enumOf(BankConnectionProblem.parse, BankConnectionProblem.render)

  given bankConnection: DbCodec[BankConnection]             = DbCodec.derived
  given connectedBankAccount: DbCodec[ConnectedBankAccount] = DbCodec.derived

  given recurringTransactionKind: DbCodec[RecurringTransactionKind] =
    ColumnCodecs.enumOf(RecurringTransactionKind.parse, RecurringTransactionKind.render)

  given frequency: DbCodec[Frequency] = ColumnCodecs.enumOf(Frequency.parse, Frequency.render)

  given objectiveKind: DbCodec[ObjectiveKind] =
    ColumnCodecs.enumOf(ObjectiveKind.parse, ObjectiveKind.render)

  given attachmentId: DbCodec[AttachmentId] =
    ColumnCodecs.uuidOf(AttachmentId.assume, _.value)

  given fileName: DbCodec[FileName] =
    ColumnCodecs.checked(DbCodec[String], FileName.either, identity)

  given attachmentMediaType: DbCodec[AttachmentMediaType] =
    ColumnCodecs.enumOf(AttachmentMediaType.parse, AttachmentMediaType.render)

  given attachment: DbCodec[Attachment] = DbCodec.derived

  given entrySum: DbCodec[EntrySum]                                 = DbCodec.derived
  given objectiveSum: DbCodec[ObjectiveSum]                         = DbCodec.derived
  given repeatedTransactionGroup: DbCodec[RepeatedTransactionGroup] = DbCodec.derived
  given pivotSum: DbCodec[PivotSum]                                 = DbCodec.derived
  given largestExpense: DbCodec[LargestExpense]                     = DbCodec.derived

  given budgetAccount: DbCodec[BudgetAccount]                               = DbCodec.derived
  given share: DbCodec[BudgetAccountShare]                                  = DbCodec.derived
  given invitation: DbCodec[BudgetAccountInvitation]                        = DbCodec.derived
  given category: DbCodec[Category]                                         = DbCodec.derived
  given payee: DbCodec[Payee]                                               = DbCodec.derived
  given tag: DbCodec[Tag]                                                   = DbCodec.derived
  given split: DbCodec[Split]                                               = DbCodec.derived
  given limit: DbCodec[CategoryLimit]                                       = DbCodec.derived
  given periodMark: DbCodec[BudgetPeriodMark]                               = DbCodec.derived
  given recurringTransaction: DbCodec[RecurringTransaction]                 = DbCodec.derived
  given rejectedRecurringTransaction: DbCodec[RejectedRecurringTransaction] = DbCodec.derived
  given objective: DbCodec[Objective]                                       = DbCodec.derived
  given fxQuote: DbCodec[FxQuote]                                           = DbCodec.derived
  given transactionTemplate: DbCodec[TransactionTemplate]                   = DbCodec.derived
  given importRecord: DbCodec[ImportRecord]                                 = DbCodec.derived

  /**
    * JSON in a text column; a value that doesn't decode is a mistake of ours, as with the other
    * checked codecs.
    */
  private def json[A](codec: JsonCodec[A]): DbCodec[A] =
    ColumnCodecs.checked(
      DbCodec[String],
      codec.decoder.decodeJson(_),
      value => codec.encoder.encodeJson(value, None).toString
    )

  given ruleConditions: DbCodec[List[RuleCondition]] = {
    import RuleJson.given
    json(JsonCodec[List[RuleCondition]])
  }

  given ruleActions: DbCodec[List[Action]] = {
    import RuleJson.given
    json(JsonCodec[List[Action]])
  }

  given rule: DbCodec[Rule] = DbCodec.derived

  /**
    * A whole transaction as JSON text; queries cast it to and from `jsonb`.
    */
  val transactionJson: DbCodec[Transaction] = {
    import TrashJson.given
    json(JsonCodec[Transaction])
  }

  given trashed: DbCodec[TrashedTransaction] = {
    given DbCodec[Transaction] = transactionJson
    DbCodec.derived
  }

  /**
    * The columns of `budget.transactions`: a transaction without its splits.
    */
  final case class TransactionRow(
      id: TransactionId,
      ownerId: Subject,
      budgetAccountId: BudgetAccountId,
      kind: TransactionKind,
      amountMinor: Long,
      date: LocalDate,
      title: Title,
      note: Option[FreeText],
      categoryId: Option[CategoryId],
      categorySource: CategorySource,
      payeeId: Option[PayeeId],
      tags: List[TagId],
      toBudgetAccountId: Option[BudgetAccountId],
      toAmountMinor: Option[Long],
      refundOf: Option[TransactionId],
      objectiveId: Option[ObjectiveId],
      recurringTransactionId: Option[RecurringTransactionId],
      dueDate: Option[LocalDate],
      excludedBudgets: List[BudgetId],
      importKey: Option[String],
      createdBy: Subject,
      createdAt: Instant,
      excludeFromStats: Boolean,
      needsReview: Boolean,
      toImportKey: Option[String]
  ) derives DbCodec {

    def toTransaction(splits: List[Split]): Transaction =
      Transaction(
        id,
        ownerId,
        budgetAccountId,
        kind,
        amountMinor,
        date,
        title,
        note,
        categoryId,
        categorySource,
        payeeId,
        tags,
        splits,
        toBudgetAccountId,
        toAmountMinor,
        refundOf,
        objectiveId,
        recurringTransactionId,
        dueDate,
        excludedBudgets,
        importKey,
        createdBy,
        createdAt,
        excludeFromStats,
        needsReview,
        toImportKey
      )

  }

  object TransactionRow {

    def of(transaction: Transaction): TransactionRow =
      TransactionRow(
        transaction.id,
        transaction.ownerId,
        transaction.budgetAccountId,
        transaction.kind,
        transaction.amountMinor,
        transaction.date,
        transaction.title,
        transaction.note,
        transaction.categoryId,
        transaction.categorySource,
        transaction.payeeId,
        transaction.tags,
        transaction.toBudgetAccountId,
        transaction.toAmountMinor,
        transaction.refundOf,
        transaction.objectiveId,
        transaction.recurringTransactionId,
        transaction.dueDate,
        transaction.excludedBudgets,
        transaction.importKey,
        transaction.createdBy,
        transaction.createdAt,
        transaction.excludeFromStats,
        transaction.needsReview,
        transaction.toImportKey
      )

  }

  /**
    * The columns of `budget.budgets`: a budget without its category limits.
    */
  final case class BudgetRow(
      id: BudgetId,
      ownerId: Subject,
      name: Title,
      amountMinor: Long,
      currency: CurrencyCode,
      recurrence: Recurrence,
      periodLength: Int,
      startDate: LocalDate,
      endDate: Option[LocalDate],
      budgetAccountIds: List[BudgetAccountId],
      categoryIds: List[CategoryId],
      excludedCategoryIds: List[CategoryId],
      income: Boolean,
      rollover: Boolean,
      pinned: Boolean,
      archived: Boolean,
      createdAt: Instant
  ) derives DbCodec {

    def toBudget(categoryLimits: List[CategoryLimit]): Budget =
      Budget(
        id,
        ownerId,
        name,
        amountMinor,
        currency,
        recurrence,
        periodLength,
        startDate,
        endDate,
        budgetAccountIds,
        categoryIds,
        excludedCategoryIds,
        income,
        rollover,
        categoryLimits,
        pinned,
        archived,
        createdAt
      )

  }

  object BudgetRow {

    def of(budget: Budget): BudgetRow =
      BudgetRow(
        budget.id,
        budget.ownerId,
        budget.name,
        budget.amountMinor,
        budget.currency,
        budget.recurrence,
        budget.periodLength,
        budget.startDate,
        budget.endDate,
        budget.budgetAccountIds,
        budget.categoryIds,
        budget.excludedCategoryIds,
        budget.income,
        budget.rollover,
        budget.pinned,
        budget.archived,
        budget.createdAt
      )

  }

}
