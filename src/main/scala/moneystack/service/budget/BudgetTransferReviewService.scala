package moneystack.service.budget

import zio.*

import moneystack.http.request.budget.TransferPair
import moneystack.http.response.budget.{
  BulkTransfer,
  LinkedTransfers,
  RejectedTransfer,
  Review,
  ReviewItem
}
import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.Period
import moneystack.repository.budget.{
  BudgetAccountRepository,
  CatalogRepository,
  ImportRepository,
  TransactionRepository
}
import resourceserver.model.jose.Subject
import BudgetChecks.*

/**
  * Transaction review queue, refund/transfer matching, bulk transfer conversions, trash/restore,
  * and import history management.
  */
private[budget] final class BudgetTransferReviewService(
    budgetAccountRepository: BudgetAccountRepository,
    catalog: CatalogRepository,
    transactionRepository: TransactionRepository,
    importRepository: ImportRepository,
    accounts: BudgetAccountCatalogService
) {

  import MoneyService.*

  def checkBulkSize(transactionIds: List[TransactionId]): IO[BudgetError, Unit] =
    check(transactionIds.nonEmpty, BudgetError.Invalid("ids must not be empty")) *>
      check(
        transactionIds.distinct.size <= MaxBulk,
        BudgetError.Invalid(s"at most $MaxBulk transactions at once")
      )

  def findOwned(
      owner: Subject,
      transactionId: TransactionId
  ): IO[BudgetError, Transaction] =
    budgetAccountRepository
      .owned(owner)
      .zip(transactionRepository.find(owner, transactionId))
      .flatMap((budgetAccounts, t) =>
        found(
          t.filter(t => t.ownerId == owner && budgetAccounts.exists(_.id == t.budgetAccountId)),
          BudgetError.TransactionNotFound(transactionId)
        )
      )

  // ---- review ----

  def review(owner: Subject, limit: Int): UIO[Review] =
    for {
      budgetAccounts <- budgetAccountRepository.owned(owner)
      waiting        <- transactionRepository.awaitingReviewCount(owner, budgetAccounts.map(_.id))
      transactions   <- transactionRepository.awaitingReview(owner, budgetAccounts.map(_.id), limit)
      listed          = transactions.map(_.id).toSet
      near           <- if (transactions.isEmpty) ZIO.succeed(Nil)
              else
                suggestions(
                  owner,
                  budgetAccounts,
                  Period(
                    transactions.map(_.date).min.minusDays(Transfers.MaxDaysApart.toLong),
                    transactions.map(_.date).max.plusDays(Transfers.MaxDaysApart.toLong)
                  ),
                  0
                )
                  .map(
                    _.filter(suggestion =>
                      listed(suggestion.expense.id) || listed(suggestion.income.id)
                    )
                  )
                  .flatMap(transferMatches(owner, _))
      byTx = near.flatMap(m => List(m.expense.id -> m, m.income.id -> m)).toMap
    } yield Review(
      waiting,
      transactions.map(t =>
        ReviewItem(
          t,
          t.kind != TransactionKind.Transfer && t.categoryId.isEmpty && t.splits.isEmpty,
          byTx.get(t.id)
        )
      )
    )

  def markReviewed(owner: Subject, transactionIds: List[TransactionId]): IO[BudgetError, Int] =
    checkBulkSize(transactionIds) *> budgetAccountRepository
      .owned(owner)
      .flatMap(budgetAccounts =>
        transactionRepository.markReviewed(owner, transactionIds.distinct, budgetAccounts.map(_.id))
      )

  def refundSuggestions(
      owner: Subject,
      transactionId: TransactionId,
      limit: Int
  ): IO[BudgetError, List[Transaction]] =
    for {
      transaction       <- findOwned(owner, transactionId)
      ownBudgetAccounts <- budgetAccountRepository.owned(owner)
      refunded          <- transactionRepository.refundedAmong(owner, List(transactionId))
      currency           = ownBudgetAccounts.find(_.id == transaction.budgetAccountId).map(_.currency)
      budgetAccountIds   = ownBudgetAccounts.filter(a => currency.contains(a.currency)).map(_.id)
      partOfRefund       = refunded.nonEmpty || transaction.refunded.nonEmpty
      (from, to)         = if (transaction.kind == TransactionKind.Income)
                     (transaction.date.minusMonths(RefundMonths), transaction.date)
                   else (transaction.date, transaction.date.plusMonths(RefundMonths))
      transactions <-
        if (partOfRefund || transaction.kind == TransactionKind.Transfer)
          ZIO.succeed(Nil)
        else
          transactionRepository.refundMatches(owner, transaction, budgetAccountIds, from, to, limit)
    } yield transactions

  // ---- transfers ----

  private def suggestions(
      owner: Subject,
      budgetAccounts: List[BudgetAccount],
      period: Period,
      minScore: Int
  ): UIO[List[TransferSuggestion]] =
    for {
      transferCandidates <-
        transactionRepository.transferCandidates(owner, budgetAccounts.map(_.id), period)
      rejected <- transactionRepository.rejectedTransfers(owner, MaxRejectedKept)
      fxTable  <- catalog.rates(budgetAccounts.map(_.currency), period)
    } yield Transfers.suggest(
      transferCandidates,
      budgetAccounts.map(a => a.id -> a).toMap,
      fxTable,
      rejected.map((e, i, _) => (e, i)).toSet,
      minScore
    )

  /**
    * With the whole transactions, which are only loaded for the suggestions that are shown.
    */
  private def transferMatches(
      owner: Subject,
      transferSuggestions: List[TransferSuggestion]
  ): UIO[List[TransferMatch]] =
    transactionRepository
      .byIds(owner, transferSuggestions.flatMap(s => List(s.expense.id, s.income.id)))
      .map { transactions =>
        val transactionsById = transactions.map(t => t.id -> t).toMap
        for {
          suggestion <- transferSuggestions
          expense    <- transactionsById.get(suggestion.expense.id)
          income     <- transactionsById.get(suggestion.income.id)
        } yield TransferMatch(expense, income, suggestion.score)
      }

  def transferSuggestions(
      owner: Subject,
      period: Period,
      minScore: Int,
      limit: Int
  ): UIO[List[TransferMatch]] =
    budgetAccountRepository
      .owned(owner)
      .flatMap(budgetAccounts => suggestions(owner, budgetAccounts, period, minScore))
      .flatMap(found => transferMatches(owner, found.take(limit)))

  private def checkPairs(transferPairs: List[TransferPair]): IO[BudgetError, List[TransferPair]] =
    check(transferPairs.nonEmpty, BudgetError.Invalid("pairs must not be empty")) *>
      check(
        transferPairs.distinct.size <= MaxPairs,
        BudgetError.Invalid(s"at most $MaxPairs pairs at once")
      )
        .as(transferPairs.distinct)

  private def ownTransactions(
      owner: Subject,
      transactionIds: List[TransactionId]
  ): UIO[Map[TransactionId, Transaction]] =
    budgetAccountRepository
      .owned(owner)
      .zipWith(transactionRepository.byIds(owner, transactionIds.distinct)) {
        (budgetAccounts, transactions) =>
          val own = budgetAccounts.map(_.id).toSet
          transactions
            .filter(t => t.ownerId == owner && own(t.budgetAccountId))
            .map(t => t.id -> t)
            .toMap
      }

  def linkTransfers(
      owner: Subject,
      transferPairs: List[TransferPair]
  ): IO[BudgetError, LinkedTransfers] =
    for {
      wanted   <- checkPairs(transferPairs)
      found    <- ownTransactions(owner, wanted.flatMap(pair => List(pair.expenseId, pair.incomeId)))
      refunded <- transactionRepository.refundedAmong(owner, found.keys.toList)
      done     <- ZIO.foreach(wanted) { pair =>
                val merged = for {
                  expense  <- found.get(pair.expenseId)
                  income   <- found.get(pair.incomeId)
                  transfer <- Transfers.merge(expense, income, refunded).toOption
                } yield transactionRepository.linkTransfer(owner, expense, income, transfer)
                merged.getOrElse(ZIO.succeed(false))
              }
      linked = done.count(identity)
    } yield LinkedTransfers(linked, wanted.size - linked)

  def rejectTransfers(owner: Subject, transferPairs: List[TransferPair]): IO[BudgetError, Int] =
    for {
      wanted   <- checkPairs(transferPairs)
      own      <- ownTransactions(owner, wanted.flatMap(pair => List(pair.expenseId, pair.incomeId)))
      now      <- Clock.instant
      rejected <- transactionRepository.rejectTransfers(
                    owner,
                    wanted
                      .filter(pair => own.contains(pair.expenseId) && own.contains(pair.incomeId))
                      .map(pair => (pair.expenseId, pair.incomeId)),
                    now
                  )
    } yield rejected

  def rejectedTransfers(owner: Subject): UIO[List[RejectedTransfer]] =
    for {
      pairs <- transactionRepository.rejectedTransfers(owner, MaxRejectedListed)
      own   <- ownTransactions(owner, pairs.flatMap((e, i, _) => List(e, i)))
    } yield pairs.flatMap((e, i, at) =>
      own.get(e).zip(own.get(i)).map((x, y) => RejectedTransfer(x, y, at))
    )

  def restoreRejected(owner: Subject, pair: TransferPair): IO[BudgetError, Unit] =
    transactionRepository
      .restoreRejectedTransfer(owner, pair.expenseId, pair.incomeId)
      .flatMap(gone => check(gone, BudgetError.TransactionNotFound(pair.expenseId)))

  def convertToTransfers(
      owner: Subject,
      transactionIds: List[TransactionId],
      budgetAccountId: BudgetAccountId,
      dryRun: Boolean
  ): IO[BudgetError, BulkTransfer] =
    for {
      _                             <- checkBulkSize(transactionIds)
      otherBudgetAccount            <- accounts.ownedBudgetAccount(owner, budgetAccountId)
      budgetAccounts                <- budgetAccountRepository.owned(owner)
      own                           <- ownTransactions(owner, transactionIds)
      refunded                      <- transactionRepository.refundedAmong(owner, transactionIds.distinct)
      byId                           = budgetAccounts.map(a => a.id -> a).toMap
      (reasons, changedTransactions) =
        transactionIds.distinct.partitionMap(transactionId =>
          own
            .get(transactionId)
            .toRight(NotATransfer.NotFound)
            .flatMap(Transfers.withBudgetAccount(_, otherBudgetAccount, byId, refunded))
        )
      _ <- transactionRepository.replaceAll(owner, changedTransactions).unless(dryRun)
    } yield BulkTransfer(
      changedTransactions.size,
      reasons.groupMapReduce(_.key)(_ => 1)(_ + _),
      !dryRun
    )

  // ---- trash & imports ----

  def deleteTransaction(owner: Subject, transactionId: TransactionId): IO[BudgetError, Unit] =
    for {
      old <- findOwned(owner, transactionId)
      now <- Clock.instant
      _   <- transactionRepository.trash(owner, old, List(old.budgetAccountId), now)
    } yield ()

  def trash(owner: Subject): UIO[List[TrashedTransaction]] =
    Clock.instant.flatMap(transactionRepository.trashed(owner, _))

  def restoreTransaction(
      owner: Subject,
      transactionId: TransactionId
  ): IO[BudgetError, Transaction] =
    for {
      trashedTransaction <- transactionRepository
                              .findTrashed(owner, transactionId)
                              .someOrFail(BudgetError.TransactionNotFound(transactionId))
      transaction       = trashedTransaction.transaction
      known            <- transactionRepository.byIds(owner, transaction.refunded).map(_.map(_.id).toSet)
      savedTransaction <- transactionRepository
                            .restore(owner, transaction.keepingRefundsOf(known))
                            .someOrFail(BudgetError.RestoreBlocked(transactionId))
    } yield savedTransaction

  def emptyTrash(owner: Subject): UIO[Int] =
    Clock.instant.flatMap(now => transactionRepository.purgeTrash(owner, now.plusSeconds(1)))

  def imports(owner: Subject): UIO[List[ImportRecord]] = importRepository.list(owner)

  def undoImport(owner: Subject, importId: ImportId): IO[BudgetError, Int] =
    importRepository.undo(owner, importId).someOrFail(BudgetError.ImportNotFound(importId))

}
