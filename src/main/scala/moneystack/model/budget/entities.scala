package moneystack.model.budget

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.text.{FreeText, Title}
import moneystack.model.Frequency
import moneystack.model.KeyedEnum
import resourceserver.model.jose.Subject

// ---------- Accounts ----------

enum BudgetAccountKind(val key: String) derives CanEqual {

  case Cash       extends BudgetAccountKind("cash")
  case Checking   extends BudgetAccountKind("checking")
  case Savings    extends BudgetAccountKind("savings")
  case CreditCard extends BudgetAccountKind("credit_card")
  case Loan       extends BudgetAccountKind("loan")
  case Investment extends BudgetAccountKind("investment")
  case Other      extends BudgetAccountKind("other")

}

object BudgetAccountKind extends KeyedEnum[BudgetAccountKind] {
  def key(a: BudgetAccountKind) = a.key
}

/**
  * A place money sits. Amounts are minor units of `currency`; credit cards and loans run negative.
  */
final case class BudgetAccount(
    id: BudgetAccountId,
    ownerId: Subject,
    name: Title,
    kind: BudgetAccountKind,
    currency: CurrencyCode,
    openingBalanceMinor: Long,
    archived: Boolean,
    createdAt: Instant
)

/**
  * Read-only access to an account for another user (household sharing).
  */
final case class BudgetAccountShare(
    budgetAccountId: BudgetAccountId,
    userId: Subject,
    createdAt: Instant
)

/**
  * An account that its owner offers to a user, who sees nothing else of it before accepting.
  */
final case class BudgetAccountInvitation(
    budgetAccountId: BudgetAccountId,
    budgetAccountName: Title,
    ownerId: Subject,
    createdAt: Instant
)

// ---------- Categories, payees, tags ----------

enum CategoryKind(val key: String) derives CanEqual {

  case Income  extends CategoryKind("income")
  case Expense extends CategoryKind("expense")

}

object CategoryKind extends KeyedEnum[CategoryKind] { def key(a: CategoryKind) = a.key }

/**
  * One level of nesting: a subcategory's totals roll up into its parent. An archived category keeps
  * its transactions but takes no new ones. New transactions in the category start with
  * `defaultTags`.
  */
final case class Category(
    id: CategoryId,
    ownerId: Subject,
    name: Title,
    kind: CategoryKind,
    parentId: Option[CategoryId],
    colour: Option[String],
    archived: Boolean,
    defaultTags: List[TagId] = Nil
)

/**
  * A merchant or counterparty. Titles matching its name or an alias pick it up, and its default
  * category with it.
  */
final case class Payee(
    id: PayeeId,
    ownerId: Subject,
    name: Title,
    aliases: List[String],
    defaultCategoryId: Option[CategoryId]
)

/**
  * `targetPct` is the most of income its spending should take, for the tag analysis.
  */
final case class Tag(id: TagId, ownerId: Subject, name: Title, targetPct: Option[BigDecimal] = None)

object Tag {

  /**
    * Most tags of a transaction, a split, a category or a rule. An import gives every row the tags
    * of its category, so without a limit a small file could fill the memory of the server.
    */
  val MaxPerItem = 50

  /**
    * `ownTagIds`, and as many of `more` as there is room for.
    */
  def added(ownTagIds: List[TagId], more: List[TagId]): List[TagId] =
    if (more.isEmpty) ownTagIds
    else (ownTagIds ++ more).distinct.take(MaxPerItem.max(ownTagIds.size))

}

// ---------- Transactions ----------

enum TransactionKind(val key: String) derives CanEqual {

  case Income   extends TransactionKind("income")
  case Expense  extends TransactionKind("expense")
  case Transfer extends TransactionKind("transfer")

}

object TransactionKind extends KeyedEnum[TransactionKind] { def key(a: TransactionKind) = a.key }

/**
  * Who set a transaction's category, so rules never overwrite a person's choice.
  */
enum CategorySource(val key: String) derives CanEqual {

  case Manual    extends CategorySource("manual")
  case Payee     extends CategorySource("payee")
  case Rule      extends CategorySource("rule")
  case Recurring extends CategorySource("recurring")
  case Unset     extends CategorySource("unset")

}

object CategorySource extends KeyedEnum[CategorySource] { def key(a: CategorySource) = a.key }

/**
  * One part of a transaction. Its `tags` cover only this part; the transaction's own tags cover all
  * of them. In a split of income, `refundOf` makes the part the refund of that purchase, so one
  * refund can cover several.
  */
final case class Split(
    categoryId: CategoryId,
    amountMinor: Long,
    note: Option[FreeText],
    tags: List[TagId] = Nil,
    refundOf: Option[TransactionId] = None
) derives CanEqual

/**
  * Income or expense on an account, or a transfer from `budgetAccountId` to `toBudgetAccountId`
  * (`toAmountMinor` differs across currencies). `refundOf` marks income that gives back an earlier
  * expense; `objectiveId` counts the money toward a goal or loan;
  * `recurringTransactionId`/`dueDate` tie it to a recurring payment.
  */
final case class Transaction(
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
    splits: List[Split],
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
    /**
      * Left out of reports and budgets, still counted in balances.
      */
    excludeFromStats: Boolean = false,
    /**
      * Imported or paid automatically, and not looked at yet.
      */
    needsReview: Boolean = false,
    /**
      * On a transfer, the import key of its receiving side, when that was imported too.
      */
    toImportKey: Option[String] = None
) derives CanEqual {

  /**
    * Its own tags and those of its splits.
    */
  def allTags: List[TagId] = (tags ++ splits.flatMap(_.tags)).distinct

  /**
    * The purchases it gives money back for.
    */
  def refunded: List[TransactionId] = (refundOf.toList ++ splits.flatMap(_.refundOf)).distinct

  /**
    * What `user` may see of it, who can see `budgetAccountIds`. Of a transfer that comes from an
    * account they can't see, that is what the statement of the receiving account would say: the
    * day, the title and the amount. The note and the links are about the other account.
    */
  def seenBy(user: Subject, budgetAccountIds: Set[BudgetAccountId]): Transaction =
    if (ownerId == user || budgetAccountIds(budgetAccountId)) this
    else
      copy(
        note = None,
        tags = Nil,
        objectiveId = None,
        recurringTransactionId = None,
        dueDate = None,
        excludedBudgets = Nil,
        needsReview = false
      )

  /**
    * Without its links to purchases other than `knownTransactionIds`, which then stay plain income.
    */
  def keepingRefundsOf(knownTransactionIds: Set[TransactionId]): Transaction =
    copy(
      refundOf = refundOf.filter(knownTransactionIds),
      splits = splits.map(s => s.copy(refundOf = s.refundOf.filter(knownTransactionIds)))
    )

}

/**
  * What a transaction that is recorded often starts from. Without `amountMinor` it is asked for
  * each time.
  */
final case class TransactionTemplate(
    id: TransactionTemplateId,
    ownerId: Subject,
    name: Title,
    budgetAccountId: BudgetAccountId,
    kind: TransactionKind,
    amountMinor: Option[Long],
    title: Title,
    note: Option[FreeText],
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    tags: List[TagId],
    toBudgetAccountId: Option[BudgetAccountId],
    createdAt: Instant
)

object TransactionTemplate {
  val MaxPerOwner = 200
}

/**
  * A deleted transaction, restorable until it is [[TrashedTransaction.KeepDays]] days old.
  */
final case class TrashedTransaction(transaction: Transaction, deletedAt: Instant)
object TrashedTransaction {
  val KeepDays = 30
}

/**
  * One CSV import into an account. `remaining` of the transactions it added are still there to
  * undo.
  */
final case class ImportRecord(
    id: ImportId,
    budgetAccountId: BudgetAccountId,
    rows: Int,
    imported: Int,
    duplicates: Int,
    remaining: Int,
    createdAt: Instant
)

/**
  * What a user set on one period of a budget, keyed by the period's first day.
  */
final case class BudgetPeriodMark(
    budgetId: BudgetId,
    periodStart: LocalDate,
    note: Option[String],
    rolloverReset: Boolean
)

// ---------- Budgets ----------

enum Recurrence(val key: String) derives CanEqual {

  case Daily   extends Recurrence("daily")
  case Weekly  extends Recurrence("weekly")
  case Monthly extends Recurrence("monthly")
  case Yearly  extends Recurrence("yearly")

  /**
    * One fixed window from `startDate` to `endDate`.
    */
  case Custom extends Recurrence("custom")

}

object Recurrence extends KeyedEnum[Recurrence] { def key(a: Recurrence) = a.key }

/**
  * A spending (or, with `income`, earning) target per period. Periods are `periodLength` units of
  * `recurrence` from `startDate`. Empty filters mean all accounts / all categories of the right
  * kind; a category filter takes its subcategories with it. With `rollover`, the previous period's
  * unspent amount is added.
  */
final case class Budget(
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
    categoryLimits: List[CategoryLimit],
    pinned: Boolean,
    archived: Boolean,
    createdAt: Instant
)

final case class CategoryLimit(categoryId: CategoryId, amountMinor: Long)

// ---------- Recurring transactions (upcoming, subscriptions, bills, instalments) ----------

enum RecurringTransactionKind(val key: String) derives CanEqual {

  case Subscription extends RecurringTransactionKind("subscription")
  case Bill         extends RecurringTransactionKind("bill")
  case Installment  extends RecurringTransactionKind("installment")
  case Repetitive   extends RecurringTransactionKind("repetitive")

}

object RecurringTransactionKind extends KeyedEnum[RecurringTransactionKind] {
  def key(a: RecurringTransactionKind) = a.key
}

/**
  * A recurring transaction. Occurrence n is due `n x interval` units after `startDate` (monthly
  * dates keep the start's day, clamped to short months). It ends after `maxOccurrences` or
  * `endDate`. `nextIndex` is the next unpaid occurrence; `autoPay` records it automatically once
  * due. With `lastDayOfMonth` it is due on the last day of its month. `movedTo` is another day for
  * the next occurrence only; the ones after it stay where they are.
  */
final case class RecurringTransaction(
    id: RecurringTransactionId,
    ownerId: Subject,
    kind: RecurringTransactionKind,
    title: Title,
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    amountMinor: Long,
    categoryId: Option[CategoryId],
    payeeId: Option[PayeeId],
    note: Option[FreeText],
    frequency: Frequency,
    interval: Int,
    startDate: LocalDate,
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    autoPay: Boolean,
    remindDaysBefore: Int,
    nextIndex: Int,
    active: Boolean,
    createdAt: Instant,
    lastDayOfMonth: Boolean = false,
    movedTo: Option[LocalDate] = None
) {

  /**
    * As it is once the next occurrence is paid or skipped.
    */
  def advanced: RecurringTransaction = copy(nextIndex = nextIndex + 1, movedTo = None)
}

/**
  * What the owner said is no recurring transaction, so that it isn't suggested again: with this
  * payee or title, and for about this amount.
  */
final case class RejectedRecurringTransaction(
    id: RejectedRecurringTransactionId,
    ownerId: Subject,
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    amountMinor: Long,
    createdAt: Instant
)

// ---------- Objectives ----------

enum ObjectiveKind(val key: String) derives CanEqual {

  /**
    * Saving toward a target: linked expenses/transfers add, linked income withdraws.
    */
  case Goal extends ObjectiveKind("goal")

  /**
    * Money lent: linked expenses are lent out, linked income is repaid.
    */
  case Lent extends ObjectiveKind("lent")

  /**
    * Money borrowed: linked income is received, linked expenses repay it.
    */
  case Borrowed extends ObjectiveKind("borrowed")

}

object ObjectiveKind extends KeyedEnum[ObjectiveKind] { def key(a: ObjectiveKind) = a.key }

final case class Objective(
    id: ObjectiveId,
    ownerId: Subject,
    kind: ObjectiveKind,
    name: Title,
    targetMinor: Long,
    currency: CurrencyCode,
    dueDate: Option[LocalDate],
    counterparty: Option[Title],
    archived: Boolean,
    createdAt: Instant
)

// ---------- Errors ----------

enum BudgetError derives CanEqual {

  case BudgetAccountNotFound(id: BudgetAccountId)
  case CategoryNotFound(id: CategoryId)
  case PayeeNotFound(id: PayeeId)
  case TagNotFound(id: TagId)
  case TransactionNotFound(id: TransactionId)
  case BudgetNotFound(id: BudgetId)
  case RecurringTransactionNotFound(id: RecurringTransactionId)
  case RejectedRecurringTransactionNotFound(id: RejectedRecurringTransactionId)
  case ObjectiveNotFound(id: ObjectiveId)
  case RuleNotFound(id: RuleId)
  case TransactionTemplateNotFound(id: TransactionTemplateId)
  case ReadOnlyBudgetAccount(id: BudgetAccountId)
  case Invalid(reason: String)
  case MissingFxRate(from: CurrencyCode, to: CurrencyCode)
  case RecurringTransactionFinished(id: RecurringTransactionId)
  case AlreadyRecorded(id: RecurringTransactionId, due: LocalDate)
  case ImportFailed(errors: List[String])
  case ImportNotFound(id: ImportId)

  /**
    * Two accounts have transfers between them, which merging the accounts would delete.
    */
  case TransfersBetween(count: Int)

  /**
    * A trashed transaction can't come back: one with its id, import key or recurring transaction
    * occurrence is there now.
    */
  case RestoreBlocked(id: TransactionId)

  /**
    * The account is offered to or shared with as many people as it can be, or its owner has offered
    * as many accounts to this one as they may.
    */
  case TooManyInvitations

  /**
    * The user sees as many accounts of others as they can.
    */
  case TooManySharedBudgetAccounts

}
