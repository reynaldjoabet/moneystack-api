package moneystack.repository.codecs.budget

import zio.json.JsonCodec

import com.github.plokhotnyuk.jsoniter_scala.core.{writeToString, JsonValueCodec}
import moneystack.model.budget.*
import moneystack.model.JsonCodecs
import moneystack.repository.codecs.{checked, enumOf, rowsAsJson, uuidArrayOf, uuidOf, given}
import com.augustnagro.magnum.pg.SqlArrayCodec
import com.augustnagro.magnum.DbCodec

// Magnum codecs for the budget tables. Rows are read by position, in the order of each class's
// fields; the splits of a transaction and the limits of a budget, which live in tables of their
// own, are read as JSON.

given budgetAccountId: DbCodec[BudgetAccountId] =
  uuidOf(BudgetAccountId.assume, _.value)

given categoryId: DbCodec[CategoryId]       = uuidOf(CategoryId.assume, _.value)
given payeeId: DbCodec[PayeeId]             = uuidOf(PayeeId.assume, _.value)
given payeeIds: SqlArrayCodec[PayeeId]      = uuidArrayOf(PayeeId.assume, _.value)
given tagId: DbCodec[TagId]                 = uuidOf(TagId.assume, _.value)
given transactionId: DbCodec[TransactionId] = uuidOf(TransactionId.assume, _.value)
given budgetId: DbCodec[BudgetId]           = uuidOf(BudgetId.assume, _.value)

given recurringTransactionId: DbCodec[RecurringTransactionId] =
  uuidOf(RecurringTransactionId.assume, _.value)

given rejectedRecurringTransactionId: DbCodec[RejectedRecurringTransactionId] =
  uuidOf(RejectedRecurringTransactionId.assume, _.value)

given objectiveId: DbCodec[ObjectiveId] = uuidOf(ObjectiveId.assume, _.value)

given transactionTemplateId: DbCodec[TransactionTemplateId] =
  uuidOf(TransactionTemplateId.assume, _.value)

given ruleId: DbCodec[RuleId]     = uuidOf(RuleId.assume, _.value)
given importId: DbCodec[ImportId] = uuidOf(ImportId.assume, _.value)

given budgetAccountIds: SqlArrayCodec[BudgetAccountId] =
  uuidArrayOf(BudgetAccountId.assume, _.value)

given categoryIds: SqlArrayCodec[CategoryId] =
  uuidArrayOf(CategoryId.assume, _.value)

given tagIds: SqlArrayCodec[TagId]       = uuidArrayOf(TagId.assume, _.value)
given budgetIds: SqlArrayCodec[BudgetId] = uuidArrayOf(BudgetId.assume, _.value)

given recurringTransactionIds: SqlArrayCodec[RecurringTransactionId] =
  uuidArrayOf(RecurringTransactionId.assume, _.value)

given transactionIds: SqlArrayCodec[TransactionId] =
  uuidArrayOf(TransactionId.assume, _.value)

given budgetAccountKind: DbCodec[BudgetAccountKind] =
  enumOf(BudgetAccountKind.parse, BudgetAccountKind.render)

given categoryKind: DbCodec[CategoryKind] =
  enumOf(CategoryKind.parse, CategoryKind.render)

given transactionKind: DbCodec[TransactionKind] =
  enumOf(TransactionKind.parse, TransactionKind.render)

given categorySource: DbCodec[CategorySource] =
  enumOf(CategorySource.parse, CategorySource.render)

given recurrence: DbCodec[Recurrence] = enumOf(Recurrence.parse, Recurrence.render)

given bankConnectionId: DbCodec[BankConnectionId] =
  uuidOf(BankConnectionId.assume, _.value)

given bankConnectionIds: SqlArrayCodec[BankConnectionId] =
  uuidArrayOf(BankConnectionId.assume, _.value)

given connectedBankAccountId: DbCodec[ConnectedBankAccountId] =
  uuidOf(ConnectedBankAccountId.assume, _.value)

given providerAccountId: DbCodec[ProviderAccountId] =
  checked(DbCodec[String], ProviderAccountId.either, _.value)

given providerTransactionId: DbCodec[ProviderTransactionId] =
  checked(DbCodec[String], ProviderTransactionId.either, _.value)

given bankProvider: DbCodec[BankProvider] =
  enumOf(BankProvider.parse, BankProvider.render)

given bankConnectionStatus: DbCodec[BankConnectionStatus] =
  enumOf(BankConnectionStatus.parse, BankConnectionStatus.render)

given bankConnectionProblem: DbCodec[BankConnectionProblem] =
  enumOf(BankConnectionProblem.parse, BankConnectionProblem.render)

given bankConnection: DbCodec[BankConnection]             = DbCodec.derived
given dueBankSetup: DbCodec[DueBankSetup]                 = DbCodec.derived
given connectedBankAccount: DbCodec[ConnectedBankAccount] = DbCodec.derived

given recurringTransactionKind: DbCodec[RecurringTransactionKind] =
  enumOf(RecurringTransactionKind.parse, RecurringTransactionKind.render)

given objectiveKind: DbCodec[ObjectiveKind] =
  enumOf(ObjectiveKind.parse, ObjectiveKind.render)

given attachmentId: DbCodec[AttachmentId] =
  uuidOf(AttachmentId.assume, _.value)

given fileName: DbCodec[FileName] =
  checked(DbCodec[String], FileName.either, identity)

given attachmentMediaType: DbCodec[AttachmentMediaType] =
  enumOf(AttachmentMediaType.parse, AttachmentMediaType.render)

given attachment: DbCodec[Attachment] = DbCodec.derived

given entrySum: DbCodec[EntrySum]                                 = DbCodec.derived
given objectiveSum: DbCodec[ObjectiveSum]                         = DbCodec.derived
given repeatedTransactionGroup: DbCodec[RepeatedTransactionGroup] = DbCodec.derived
given pivotSum: DbCodec[PivotSum]                                 = DbCodec.derived
given transferCandidate: DbCodec[TransferCandidate]               = DbCodec.derived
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
given transactionTemplate: DbCodec[TransactionTemplate]                   = DbCodec.derived
given importRecord: DbCodec[ImportRecord]                                 = DbCodec.derived

/**
  * JSON in a text column; a value that doesn't decode is a mistake of ours, as with the other
  * checked codecs.
  */
private def json[A: JsonValueCodec](codec: JsonCodec[A]): DbCodec[A] =
  checked(
    DbCodec[String],
    text => JsonCodecs.readStored[A](text).orElse(codec.decoder.decodeJson(text)),
    value => writeToString(value)
  )

given ruleConditions: DbCodec[List[RuleCondition]] = {
  import RuleJson.given
  import RuleJson.Codecs.given
  given JsonValueCodec[List[RuleCondition]] = JsonCodecs.stored[List[RuleCondition]]
  json(JsonCodec[List[RuleCondition]])
}

given ruleActions: DbCodec[List[Action]] = {
  import RuleJson.given
  import RuleJson.Codecs.given
  given JsonValueCodec[List[Action]] = JsonCodecs.stored[List[Action]]
  json(JsonCodec[List[Action]])
}

given rule: DbCodec[Rule] = DbCodec.derived

given splits: DbCodec[List[Split]] = {
  import io.github.iltotore.iron.jsoniter.given
  rowsAsJson(JsonCodecs.stored[List[Split]])
}

given transaction: DbCodec[Transaction] = DbCodec.derived

given categoryLimits: DbCodec[List[CategoryLimit]] = {
  import io.github.iltotore.iron.jsoniter.given
  rowsAsJson(JsonCodecs.stored[List[CategoryLimit]])
}

given budget: DbCodec[Budget] = DbCodec.derived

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
