package moneystack.model.budget

import moneystack.http.request.budget.Filter
import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxTable}
import resourceserver.model.jose.Subject
import cats.syntax.all.*

/**
  * What the queries of `TransactionRepository.page` and `EntryRepository` have to answer, written
  * over lists. `BudgetQueriesSpec` compares the two.
  */
object InMemoryReports {

  def entries(
      transactions: List[Transaction],
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      fxTable: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[(TransactionId, Entry)]] = {
    val byId = transactions.map(t => t.id -> t).toMap
    // A refund of an excluded purchase is left out too, so the category's spending can't go negative.
    def ofExcluded(purchaseId: Option[TransactionId]) =
      purchaseId.flatMap(byId.get).exists(_.excludeFromStats)
    def excluded(transaction: Transaction) =
      transaction.excludeFromStats || ofExcluded(transaction.refundOf)
    transactions
      .filter(t => t.kind != TransactionKind.Transfer && !excluded(t))
      .foldLeft[Either[BudgetError, List[(TransactionId, Entry)]]](Right(Nil)) {
        (collected, transaction) =>
          val budgetAccountCurrency =
            budgetAccounts.get(transaction.budgetAccountId).map(_.currency).getOrElse(currency)
          def converted(minor: Long) =
            Reports.convert(fxTable, minor, budgetAccountCurrency, currency, transaction.date)
          collected.flatMap { list =>
            (transaction.kind, transaction.refundOf) match {
              case (TransactionKind.Income, Some(original)) =>
                converted(-transaction.amountMinor).map(a =>
                  transaction.id -> Entry(
                    transaction.date,
                    transaction.budgetAccountId,
                    CategoryKind.Expense,
                    transaction.categoryId.orElse(byId.get(original).flatMap(_.categoryId)),
                    a,
                    transaction.excludedBudgets,
                    transaction.tags
                  ) :: list
                )
              case (transactionKind, _) =>
                val categoryKind =
                  if (transactionKind == TransactionKind.Income) CategoryKind.Income
                  else CategoryKind.Expense
                def entry(
                    categoryKind: CategoryKind,
                    categoryId: Option[CategoryId],
                    amount: Long,
                    tagIds: List[TagId]
                ) =
                  converted(amount)
                    .map(a =>
                      transaction.id -> Entry(
                        transaction.date,
                        transaction.budgetAccountId,
                        categoryKind,
                        categoryId,
                        a,
                        transaction.excludedBudgets,
                        tagIds
                      )
                    )
                val parts =
                  if (transaction.splits.isEmpty)
                    List(
                      entry(
                        categoryKind,
                        transaction.categoryId,
                        transaction.amountMinor,
                        transaction.tags
                      )
                    )
                  else
                    transaction.splits.filterNot(split => ofExcluded(split.refundOf)).map { split =>
                      val tagIds = (transaction.tags ++ split.tags).distinct
                      if (split.refundOf.isDefined)
                        entry(
                          CategoryKind.Expense,
                          Some(split.categoryId),
                          -split.amountMinor,
                          tagIds
                        )
                      else entry(categoryKind, Some(split.categoryId), split.amountMinor, tagIds)
                    }
                parts.sequence.map(_.reverse ++ list)
            }
          }
      }
      .map(_.reverse)
  }

  /**
    * Tagged transfers as spending from the account they leave, for a tag analysis that counts money
    * moved to savings. Only transfers out of one of `accounts` count, so a transfer between two of
    * them counts once.
    */
  def transferEntries(
      transactions: List[Transaction],
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      fxTable: FxTable,
      currency: CurrencyCode
  ): Either[BudgetError, List[(TransactionId, Entry)]] =
    transactions
      .filter(t => t.kind == TransactionKind.Transfer && t.tags.nonEmpty && !t.excludeFromStats)
      .flatMap(t => budgetAccounts.get(t.budgetAccountId).map(t -> _))
      .traverse { case (transaction, budgetAccount) =>
        Reports
          .convert(
            fxTable,
            transaction.amountMinor,
            budgetAccount.currency,
            currency,
            transaction.date
          )
          .map(a =>
            transaction.id -> Entry(
              transaction.date,
              transaction.budgetAccountId,
              CategoryKind.Expense,
              None,
              a,
              transaction.excludedBudgets,
              transaction.tags
            )
          )
      }

  /**
    * The transactions of `owner` that can become one side of a transfer.
    */
  def transferCandidates(
      owner: Subject,
      transactions: List[Transaction]
  ): List[TransferCandidate] = {
    val refunded = transactions.flatMap(_.refunded).toSet
    transactions
      .filter(t =>
        t.ownerId == owner && t.kind != TransactionKind.Transfer && t.refunded.isEmpty && !refunded(
          t.id
        ) && t.splits.isEmpty && t.recurringTransactionId.isEmpty && t.objectiveId.isEmpty
      )
      .sortBy(t => (t.date, t.createdAt))
      .map(t => TransferCandidate(t.id, t.budgetAccountId, t.kind, t.amountMinor, t.date))
  }

  /**
    * Those of `transactions` that `filter` lets through, newest first, at most its limit.
    */
  def select(
      filter: Filter,
      transactions: List[Transaction],
      budgetAccounts: Map[BudgetAccountId, BudgetAccount],
      fxTable: FxTable
  ): Either[BudgetError, List[Transaction]] = {
    import filter.*
    val text        = search.map(_.trim.toLowerCase).filter(_.nonEmpty)
    val searchMinor = text.flatMap(BudgetCsv.amount).map(_.abs * 100)

    def found(transaction: Transaction) = text.forall(q =>
      transaction.title.toLowerCase.contains(q) || transaction.note.exists(
        _.toLowerCase.contains(q)
      ) ||
        searchMinor.exists(a =>
          (transaction.amountMinor :: transaction.toAmountMinor.toList).exists(m =>
            a == BigDecimal(m)
          )
        )
    )
    def tagged(transaction: Transaction) = {
      val transactionTagIds = transaction.allTags
      (tags.isEmpty || transactionTagIds.exists(tags.contains)) && !transactionTagIds.exists(
        excludedTags.contains
      )
    }
    def inRange(transaction: Transaction): Either[BudgetError, Boolean] =
      if (minAmountMinor.isEmpty && maxAmountMinor.isEmpty) Right(true)
      else {
        val own = budgetAccounts.get(transaction.budgetAccountId).map(_.currency)
        (own, currency)
          .mapN((from, to) =>
            Reports.convert(fxTable, transaction.amountMinor, from, to, transaction.date)
          )
          .getOrElse(Right(transaction.amountMinor))
          .map(a => minAmountMinor.forall(a >= _) && maxAmountMinor.forall(a <= _))
      }
    transactions
      .filter(transaction =>
        category.forall(c =>
          transaction.categoryId.contains(c) || transaction.splits.exists(_.categoryId == c)
        ) && tagged(transaction) && found(transaction)
      )
      .filterA(inRange)
      .map(_.sortBy(t => (t.date, t.createdAt)).reverse.take(limit))
  }

}
