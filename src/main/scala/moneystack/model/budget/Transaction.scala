package moneystack.model.budget

import java.time.{Instant, LocalDate}

import moneystack.model.{FreeText, Title}
import resourceserver.model.jose.Subject

/**
  * Income or expense on an account, or a transfer from `budgetAccountId` to `toBudgetAccountId`.
  * `recurringTransactionId` and `dueDate` tie it to a recurring payment.
  *
  * @param toAmountMinor
  *   differs from `amountMinor` across currencies
  * @param refundOf
  *   marks income that gives back an earlier expense
  * @param objectiveId
  *   counts the money toward a goal or loan
  * @param excludeFromStats
  *   left out of reports and budgets, still counted in balances
  * @param needsReview
  *   imported or paid automatically, and not looked at yet
  * @param toImportKey
  *   on a transfer, the import key of its receiving side, when that was imported too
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
    excludeFromStats: Boolean = false,
    needsReview: Boolean = false,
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
