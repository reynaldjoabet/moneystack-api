package moneystack.repository.budget

import java.time.{Instant, LocalDate}

import zio.*

import moneystack.model.{Period, StorageUnits}
import moneystack.model.budget.*
import moneystack.repository.codecs.budget.{transactionJson, given}
import moneystack.repository.codecs.given
import moneystack.repository.UserDatabase
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Transactions with their splits. Each method runs on its own connection; `insertIfNew` runs
  * inside a transaction the caller holds, for writes that must commit with other changes.
  */
final class TransactionRepository(database: UserDatabase) {

  import TransactionRepository.*

  def insert(transaction: Transaction): UIO[Transaction] =
    database.transactAs(transaction.ownerId) {
      val savedTransaction =
        sql"INSERT INTO budget.transactions ($Columns) VALUES (${values(transaction)}) RETURNING ${saved(transaction)}"
          .returning[Transaction]
          .run()
          .head
      writeSplits(transaction)
      savedTransaction
    }

  /**
    * Replaces a transaction and its splits; `None` if it is gone.
    */
  def replace(user: Subject, transaction: Transaction): UIO[Option[Transaction]] =
    database.transactAs(user) {
      val transactionIds =
        sql"UPDATE budget.transactions SET ($Columns) = (${values(transaction)}) WHERE id = ${transaction.id} RETURNING id"
          .returning[TransactionId]
          .run()
      transactionIds.headOption.map { _ =>
        writeSplits(transaction)
        transaction
      }
    }

  /**
    * Replaces these transactions and their splits in one transaction, in id order so two runs can't
    * deadlock. One that was deleted since it was read stays deleted, and the others are still
    * replaced.
    */
  def replaceAll(user: Subject, transactions: List[Transaction]): UIO[Unit] =
    ZIO
      .unless(transactions.isEmpty)(
        database.transactAs(user)(transactions.sortBy(_.id.value).foreach { t =>
          val replaced =
            sql"UPDATE budget.transactions SET ($Columns) = (${values(t)}) WHERE id = ${t.id}".update
              .run()
          if (replaced > 0) writeSplits(t)
        })
      )
      .unit

  /**
    * Transactions touching any of `budgetAccountIds` (as source or transfer destination).
    */
  def forBudgetAccounts(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId]
  ): UIO[List[Transaction]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(all(touching(budgetAccountIds)))

  /**
    * As [[forBudgetAccounts]], dated `from` to `to` inclusive.
    */
  def between(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      from: LocalDate,
      to: LocalDate
  ): UIO[List[Transaction]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else database.readAs(user)(dated(budgetAccountIds, from, to))

  /**
    * As [[between]], or `None`, without loading them, if they are more than `allowedStorageUnits`.
    * They are counted as in `UsageRepository`: splits, long notes and many tags count too.
    */
  def betweenIfWithinLimit(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      from: LocalDate,
      to: LocalDate,
      allowedStorageUnits: StorageUnits
  ): UIO[Option[List[Transaction]]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Some(Nil))
    else
      database.readAs(user) {
        // Which rows the LIMIT leaves out doesn't matter: there are too many then
        val size = sql"""
          WITH asked AS (
            SELECT t.id, octet_length(t.note) AS note_bytes, cardinality(t.tags) AS tags FROM budget.transactions t
            WHERE ${touching(budgetAccountIds)} AND t.tx_date BETWEEN $from AND $to
            LIMIT ${allowedStorageUnits.value + 1}
          )
          SELECT (SELECT count(*) + coalesce(sum(note_bytes), 0) / 1000 + coalesce(sum(tags), 0) / 10 FROM asked) +
                 (SELECT count(*) + coalesce(sum(octet_length(s.note)), 0) / 1000 + coalesce(sum(cardinality(s.tags)), 0) / 10
                  FROM budget.transaction_splits s JOIN asked ON asked.id = s.transaction_id)"""
          .query[Long]
          .run()
          .head
        Option
          .when(StorageUnits.assume(size).fitsIn(allowedStorageUnits))(
            dated(budgetAccountIds, from, to)
          )
      }

  private def dated(budgetAccountIds: List[BudgetAccountId], from: LocalDate, to: LocalDate)(using
      DbCon
  ): List[Transaction] =
    all(sql"${touching(budgetAccountIds)} AND t.tx_date BETWEEN $from AND $to")

  /**
    * The newest transactions that `transactionQuery` lets through.
    */
  def page(user: Subject, transactionQuery: TransactionQuery): UIO[List[Transaction]] =
    // PostgreSQL has no text with a NUL, so nothing contains one
    if (
      transactionQuery.budgetAccounts.isEmpty || transactionQuery.search.exists(
        _.text.contains('\u0000')
      )
    ) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT $WithSplits FROM budget.transactions t WHERE ${matching(
            transactionQuery
          )} AND ${amounts(
            transactionQuery
          )}
                ORDER BY t.tx_date DESC, t.created_at DESC, t.id DESC LIMIT ${transactionQuery.limit}"""
          .query[Transaction]
          .run()
          .toList
      )

  /**
    * Whether `transactionQuery` lets anything through that left one of `fromBudgetAccountIds`,
    * whatever its amount.
    */
  def exists(
      user: Subject,
      transactionQuery: TransactionQuery,
      fromBudgetAccountIds: List[BudgetAccountId]
  ): UIO[Boolean] =
    if (
      transactionQuery.budgetAccounts.isEmpty || fromBudgetAccountIds.isEmpty || transactionQuery.search
        .exists(
          _.text.contains('\u0000')
        )
    )
      ZIO.succeed(false)
    else
      database.readAs(user)(
        sql"SELECT EXISTS (SELECT 1 FROM budget.transactions t WHERE ${matching(transactionQuery)} AND t.account_id = ANY($fromBudgetAccountIds))"
          .query[Boolean]
          .run()
          .head
      )

  def find(user: Subject, transactionId: TransactionId): UIO[Option[Transaction]] =
    database.readAs(user)(
      sql"SELECT $WithSplits FROM budget.transactions t WHERE id = $transactionId"
        .query[Transaction]
        .run()
        .headOption
    )

  def byIds(user: Subject, transactionIds: List[TransactionId]): UIO[List[Transaction]] =
    if (transactionIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"SELECT $WithSplits FROM budget.transactions t WHERE id = ANY($transactionIds)"
          .query[Transaction]
          .run()
          .toList
      )

  /**
    * The newest `limit` transactions in `budgetAccountIds` that wait for review.
    */
  def awaitingReview(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      limit: Int
  ): UIO[List[Transaction]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT $WithSplits FROM budget.transactions t WHERE needs_review AND account_id = ANY($budgetAccountIds)
              ORDER BY tx_date DESC, created_at DESC, id LIMIT $limit"""
          .query[Transaction]
          .run()
          .toList
      )

  def awaitingReviewCount(user: Subject, budgetAccountIds: List[BudgetAccountId]): UIO[Int] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(0)
    else
      database.readAs(user)(
        sql"SELECT count(*)::int4 FROM budget.transactions WHERE needs_review AND account_id = ANY($budgetAccountIds)"
          .query[Int]
          .run()
          .head
      )

  /**
    * Marks those of `transactionIds` that are in `budgetAccountIds` and wait for review as
    * reviewed; answers how many did.
    */
  def markReviewed(
      user: Subject,
      transactionIds: List[TransactionId],
      budgetAccountIds: List[BudgetAccountId]
  ): UIO[Int] =
    if (transactionIds.isEmpty || budgetAccountIds.isEmpty) ZIO.succeed(0)
    else
      database.transactAs(user)(
        sql"UPDATE budget.transactions SET needs_review = false WHERE needs_review AND id = ANY($transactionIds) AND account_id = ANY($budgetAccountIds)".update
          .run()
      )

  /**
    * Those of `transactionIds` that some refund gives money back for.
    */
  def refundedAmong(user: Subject, transactionIds: List[TransactionId]): UIO[Set[TransactionId]] =
    if (transactionIds.isEmpty) ZIO.succeed(Set.empty)
    else
      database.readAs(user)(
        sql"""SELECT refund_of FROM budget.transactions WHERE refund_of = ANY($transactionIds)
              UNION SELECT refund_of FROM budget.transaction_splits WHERE refund_of = ANY($transactionIds)"""
          .query[TransactionId]
          .run()
          .toSet
      )

  /**
    * The income and expenses of `owner` that can become one side of a transfer. Left out is what
    * `Transfers.merge` refuses: refunds and what has one, what is split, and what belongs to a
    * recurring transaction or an objective.
    */
  def transferCandidates(
      owner: Subject,
      budgetAccountIds: List[BudgetAccountId],
      period: Period
  ): UIO[List[TransferCandidate]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(owner)(
        sql"""SELECT t.id, t.account_id, t.kind, t.amount_minor, t.tx_date FROM budget.transactions t
              WHERE t.account_id = ANY($budgetAccountIds) AND t.tx_date BETWEEN ${period.from} AND ${period.to}
                AND t.owner_id = $owner AND t.kind <> 'transfer' AND t.refund_of IS NULL
                AND t.recurring_transaction_id IS NULL AND t.objective_id IS NULL
                AND NOT EXISTS (SELECT 1 FROM budget.transaction_splits s WHERE s.transaction_id = t.id)
                AND NOT EXISTS (SELECT 1 FROM budget.transactions refund WHERE refund.refund_of = t.id)
                AND NOT EXISTS (SELECT 1 FROM budget.transaction_splits refund WHERE refund.refund_of = t.id)
              ORDER BY t.tx_date, t.created_at""".query[TransferCandidate].run().toList
      )

  /**
    * The income or expenses in `budgetAccountIds` that can be the other side of a refund: purchases
    * of at least the amount of `transaction` before it if it is income, else income of at most its
    * amount after it. Those that are part of a refund already are left out, and so is what a
    * recurring transaction recorded. First those of the same amount, then of the same payee, then
    * the closest day.
    */
  def refundMatches(
      user: Subject,
      transaction: Transaction,
      budgetAccountIds: List[BudgetAccountId],
      from: LocalDate,
      to: LocalDate,
      limit: Int
  ): UIO[List[Transaction]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else {
      val otherSide =
        if (transaction.kind == TransactionKind.Income)
          sql"t.kind = 'expense' AND t.amount_minor >= ${transaction.amountMinor}"
        else sql"t.kind = 'income' AND t.amount_minor <= ${transaction.amountMinor}"
      database.readAs(user)(
        sql"""SELECT $WithSplits FROM budget.transactions t
                WHERE t.account_id = ANY($budgetAccountIds) AND t.owner_id = ${transaction.ownerId}
                  AND t.tx_date BETWEEN $from AND $to AND $otherSide
                  AND t.refund_of IS NULL AND t.recurring_transaction_id IS NULL
                  AND NOT EXISTS (SELECT 1 FROM budget.transactions r WHERE r.refund_of = t.id)
                  AND NOT EXISTS (SELECT 1 FROM budget.transaction_splits s WHERE s.refund_of = t.id)
                  AND NOT EXISTS (SELECT 1 FROM budget.transaction_splits s
                                  WHERE s.transaction_id = t.id AND s.refund_of IS NOT NULL)
                ORDER BY t.amount_minor = ${transaction.amountMinor} DESC,
                         coalesce(t.payee_id = ${transaction.payeeId}, false) DESC,
                         abs(t.tx_date - ${transaction.date}), t.created_at DESC, t.id
                LIMIT $limit""".query[Transaction].run().toList
      )
    }

  /**
    * Replaces `expense` with `transfer` and deletes `income`, its other side. False, changing
    * nothing, if either has changed since it was read, for example linked by another request. The
    * income always goes first, so that two requests sharing a transaction wait for each other
    * rather than deadlock.
    */
  def linkTransfer(
      user: Subject,
      expense: Transaction,
      income: Transaction,
      transfer: Transaction
  ): UIO[Boolean] =
    database
      .transactOrRollbackAs(user) {
        val deleted =
          sql"""DELETE FROM budget.transactions WHERE id = ${income.id} AND kind = 'income'
                          AND account_id = ${income.budgetAccountId} AND amount_minor = ${income.amountMinor}""".update
            .run()
        val linked =
          if (deleted == 1)
            sql"""UPDATE budget.transactions SET ($Columns) = (${values(
                transfer
              )}) WHERE id = ${expense.id} AND kind = 'expense'
                                            AND account_id = ${expense.budgetAccountId} AND amount_minor = ${expense.amountMinor}""".update
              .run()
          else 0
        Either.cond(linked == 1, (), ())
      }
      .isSuccess

  /**
    * Records that these (expense, income) pairs are not one transfer; answers how many are new.
    */
  def rejectTransfers(
      owner: Subject,
      pairs: List[(TransactionId, TransactionId)],
      at: Instant
  ): UIO[Int] =
    if (pairs.isEmpty) ZIO.succeed(0)
    else {
      val (expenses, incomes) = pairs.unzip
      database.transactAs(owner)(
        sql"""INSERT INTO budget.transfer_rejections (expense_id, income_id, owner_id, created_at)
              SELECT p.expense_id, p.income_id, $owner, $at FROM unnest($expenses, $incomes) AS p(expense_id, income_id)
              ON CONFLICT DO NOTHING""".update.run()
      )
    }

  /**
    * `owner`'s rejected (expense, income) pairs, newest first.
    */
  def rejectedTransfers(
      owner: Subject,
      limit: Int
  ): UIO[List[(TransactionId, TransactionId, Instant)]] =
    database.readAs(owner)(
      sql"""SELECT expense_id, income_id, created_at FROM budget.transfer_rejections WHERE owner_id = $owner
            ORDER BY created_at DESC, expense_id, income_id LIMIT $limit"""
        .query[(TransactionId, TransactionId, Instant)]
        .run()
        .toList
    )

  /**
    * Lets the pair be suggested again; false if it wasn't rejected.
    */
  def restoreRejectedTransfer(
      owner: Subject,
      expenseId: TransactionId,
      incomeId: TransactionId
  ): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM budget.transfer_rejections WHERE expense_id = $expenseId AND income_id = $incomeId AND owner_id = $owner".update
        .run() > 0
    )

  /**
    * What transactions dated up to `asOf` moved in or out of each of `budgetAccountIds`: the SQL
    * form of `Reports.effects`.
    */
  def balanceChanges(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      asOf: LocalDate
  ): UIO[Map[BudgetAccountId, Long]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Map.empty)
    else
      database.readAs(user)(
        sql"""SELECT account, sum(delta)::int8 FROM (
                SELECT account_id AS account, CASE kind WHEN 'income' THEN amount_minor ELSE -amount_minor END AS delta
                FROM budget.transactions WHERE account_id = ANY($budgetAccountIds) AND tx_date <= $asOf
                UNION ALL
                SELECT to_account_id, coalesce(to_amount_minor, amount_minor)
                FROM budget.transactions WHERE to_account_id = ANY($budgetAccountIds) AND tx_date <= $asOf
              ) AS movements GROUP BY account""".query[(BudgetAccountId, Long)].run().toMap
      )

  /**
    * As [[balanceChanges]], for the days until each of `until` and after the one before it. They
    * are in order, and the first has everything before it too.
    */
  def balanceChangesUntil(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      until: List[LocalDate]
  ): UIO[List[(BudgetAccountId, LocalDate, Long)]] =
    if (budgetAccountIds.isEmpty || until.isEmpty) ZIO.succeed(Nil)
    else {
      val next = until.map(_.plusDays(1))
      database.readAs(user)(
        sql"""SELECT account, day, sum(delta)::int8 FROM (
                SELECT account, ($until)[width_bucket(tx_date, $next) + 1] AS day, delta FROM (
                  SELECT account_id AS account, tx_date, CASE kind WHEN 'income' THEN amount_minor ELSE -amount_minor END AS delta
                  FROM budget.transactions WHERE account_id = ANY($budgetAccountIds) AND tx_date <= ${until.last}
                  UNION ALL
                  SELECT to_account_id, tx_date, coalesce(to_amount_minor, amount_minor)
                  FROM budget.transactions WHERE to_account_id = ANY($budgetAccountIds) AND tx_date <= ${until.last}
                ) AS movements
              ) AS dated GROUP BY account, day ORDER BY day, account"""
          .query[(BudgetAccountId, LocalDate, Long)]
          .run()
          .toList
      )
    }

  /**
    * As [[balanceChanges]], per day, for every day from `from` to `asOf` on which something moved.
    * What moved earlier is all on the day before `from`.
    */
  def balanceChangesByDay(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      from: LocalDate,
      asOf: LocalDate
  ): UIO[List[(BudgetAccountId, LocalDate, Long)]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT account, day, sum(delta)::int8 FROM (
                SELECT account_id AS account, greatest(tx_date, ${from.minusDays(
            1
          )}) AS day, CASE kind WHEN 'income' THEN amount_minor ELSE -amount_minor END AS delta
                FROM budget.transactions WHERE account_id = ANY($budgetAccountIds) AND tx_date <= $asOf
                UNION ALL
                SELECT to_account_id, greatest(tx_date, ${from.minusDays(
            1
          )}), coalesce(to_amount_minor, amount_minor)
                FROM budget.transactions WHERE to_account_id = ANY($budgetAccountIds) AND tx_date <= $asOf
              ) AS movements GROUP BY account, day ORDER BY day, account"""
          .query[(BudgetAccountId, LocalDate, Long)]
          .run()
          .toList
      )

  /**
    * Sets `exclude_from_stats` on those of `transactionIds` that are in `budgetAccountIds`; answers
    * how many changed.
    */
  def setExcludeFromStats(
      user: Subject,
      transactionIds: List[TransactionId],
      budgetAccountIds: List[BudgetAccountId],
      excluded: Boolean
  ): UIO[Int] =
    if (transactionIds.isEmpty || budgetAccountIds.isEmpty) ZIO.succeed(0)
    else
      database.transactAs(user)(
        sql"""UPDATE budget.transactions SET exclude_from_stats = $excluded
              WHERE id = ANY($transactionIds) AND account_id = ANY($budgetAccountIds)""".update
          .run()
      )

  /**
    * The days on which `user` recorded a transaction touching `budgetAccountIds`.
    */
  def loggedDays(budgetAccountIds: List[BudgetAccountId], user: Subject): UIO[Set[LocalDate]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Set.empty)
    else
      database.readAs(user)(
        sql"SELECT DISTINCT t.tx_date FROM budget.transactions t WHERE t.created_by = $user AND ${touching(budgetAccountIds)}"
          .query[LocalDate]
          .run()
          .toSet
      )

  /**
    * The import keys already recorded in `budgetAccountId`, also as the receiving side of a
    * transfer, for de-duplicating a CSV import.
    */
  def importKeys(user: Subject, budgetAccountId: BudgetAccountId): UIO[Set[String]] =
    database.readAs(user)(
      sql"""SELECT import_key FROM budget.transactions WHERE account_id = $budgetAccountId AND import_key IS NOT NULL
            UNION SELECT to_import_key FROM budget.transactions WHERE to_account_id = $budgetAccountId AND to_import_key IS NOT NULL"""
        .query[String]
        .run()
        .toSet
    )

  /**
    * Deletes `transaction`, if it is in one of `budgetAccountIds`, and keeps a copy in its owner's
    * trash.
    */
  def trash(
      user: Subject,
      transaction: Transaction,
      budgetAccountIds: List[BudgetAccountId],
      at: Instant
  ): UIO[Boolean] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(false)
    else
      database.transactAs(user) {
        val deleted =
          sql"DELETE FROM budget.transactions WHERE id = ${transaction.id} AND account_id = ANY($budgetAccountIds)".update
            .run()
        deleted > 0 && {
          given DbCodec[Transaction] = transactionJson
          val _                      =
            sql"""INSERT INTO budget.transaction_trash (id, owner_id, account_id, data, deleted_at)
                        VALUES (${transaction.id}, ${transaction.ownerId}, ${transaction.budgetAccountId}, $transaction::jsonb, $at)""".update
              .run()
          true
        }
      }

  /**
    * The owner's most recently deleted transactions, at most `TrashLimit`.
    */
  def trashed(owner: Subject, now: Instant): UIO[List[TrashedTransaction]] =
    database.maintainAs(owner) {
      // Listing the trash may expire old rows even during deletion. Emptying it explicitly
      // remains a guarded user write.
      val cutoff = now.minus(java.time.Duration.ofDays(TrashedTransaction.KeepDays.toLong))
      val _      =
        sql"DELETE FROM budget.transaction_trash WHERE owner_id = $owner AND deleted_at < $cutoff".update
          .run()
      sql"""SELECT data::text, deleted_at FROM budget.transaction_trash WHERE owner_id = $owner
            ORDER BY deleted_at DESC, id LIMIT $TrashLimit""".query[TrashedTransaction].run().toList
    }

  def findTrashed(owner: Subject, transactionId: TransactionId): UIO[Option[TrashedTransaction]] =
    database.readAs(owner)(
      sql"SELECT data::text, deleted_at FROM budget.transaction_trash WHERE owner_id = $owner AND id = $transactionId"
        .query[TrashedTransaction]
        .run()
        .headOption
    )

  /**
    * Puts `transaction` back and takes it out of the trash; `None` if something now in its place
    * (same id, import key or recurring transaction occurrence) prevents it.
    */
  def restore(user: Subject, transaction: Transaction): UIO[Option[Transaction]] =
    database.transactAs(user) {
      insertIfNew(transaction).map { restoredTransaction =>
        PostgresDatabase.expectOneRow(
          sql"DELETE FROM budget.transaction_trash WHERE owner_id = ${transaction.ownerId} AND id = ${transaction.id}".update
            .run()
        )
        restoredTransaction
      }
    }

  /**
    * Removes `owner`'s trash deleted before `before`.
    */
  def purgeTrash(owner: Subject, before: Instant): UIO[Int] =
    database.transactAs(owner)(
      sql"DELETE FROM budget.transaction_trash WHERE owner_id = $owner AND deleted_at < $before".update
        .run()
    )

}

object TransactionRepository {

  /**
    * Most trashed transactions listed.
    */
  val TrashLimit = 500

  // Before and after the splits, in the order of `Transaction`'s fields
  private val ColumnsBeforeSplits =
    "id, owner_id, account_id, kind, amount_minor, tx_date, title, note, category_id, category_source, payee_id, tags"

  private val ColumnsAfterSplits =
    """to_account_id, to_amount_minor, refund_of, objective_id, recurring_transaction_id, due_date, excluded_budgets, import_key,
       created_by, created_at, exclude_from_stats, needs_review, to_import_key"""

  /**
    * Of the table itself, which has no splits. [[values]] has what goes in them.
    */
  private val Columns = SqlLiteral(s"$ColumnsBeforeSplits, $ColumnsAfterSplits")

  // The splits `s` of a transaction, as JSON
  private val SplitsAsJson =
    """jsonb_agg(jsonb_build_object('categoryId', s.category_id, 'amountMinor', s.amount_minor,
                                    'note', s.note, 'tags', s.tags, 'refundOf', s.refund_of)
                 ORDER BY s.position)"""

  /**
    * A whole transaction, of a query that calls the table `t`. It looks up the splits of each
    * transaction by itself, which is fast for a page; [[all]] is for many.
    */
  private val WithSplits = SqlLiteral(
    s"""$ColumnsBeforeSplits,
        (SELECT coalesce($SplitsAsJson, '[]') FROM budget.transaction_splits s WHERE s.transaction_id = t.id),
        $ColumnsAfterSplits"""
  )

  // The columns of `t` and, in between, the splits that [[all]] has gathered
  private val WithGatheredSplits = SqlLiteral(
    s"$ColumnsBeforeSplits, coalesce(gathered.splits, '[]'), $ColumnsAfterSplits"
  )

  /**
    * All transactions `t` that `condition` lets through, the oldest first. Their splits are
    * gathered once and then joined: with 50,000 transactions a lookup for each took a third longer.
    */
  private def all(condition: Frag)(using DbCon): List[Transaction] =
    sql"""WITH asked AS (SELECT $Columns FROM budget.transactions t WHERE $condition)
          SELECT $WithGatheredSplits FROM asked
          LEFT JOIN (
            SELECT s.transaction_id, ${SqlLiteral(SplitsAsJson)} AS splits
            FROM budget.transaction_splits s JOIN asked ON asked.id = s.transaction_id
            GROUP BY s.transaction_id
          ) gathered ON gathered.transaction_id = asked.id
          ORDER BY tx_date, created_at""".query[Transaction].run().toList

  /**
    * For `RETURNING`: the transaction as it was saved, with its splits, which are written next.
    */
  private def saved(transaction: Transaction): Frag =
    sql"${SqlLiteral(ColumnsBeforeSplits)}, ${transaction.splits}::jsonb, ${SqlLiteral(ColumnsAfterSplits)}"

  private def values(transaction: Transaction): Frag =
    sql"""${transaction.id}, ${transaction.ownerId}, ${transaction.budgetAccountId}, ${transaction.kind},
          ${transaction.amountMinor}, ${transaction.date}, ${transaction.title}, ${transaction.note},
          ${transaction.categoryId}, ${transaction.categorySource}, ${transaction.payeeId}, ${transaction.tags},
          ${transaction.toBudgetAccountId}, ${transaction.toAmountMinor}, ${transaction.refundOf},
          ${transaction.objectiveId}, ${transaction.recurringTransactionId}, ${transaction.dueDate},
          ${transaction.excludedBudgets}, ${transaction.importKey}, ${transaction.createdBy}, ${transaction.createdAt},
          ${transaction.excludeFromStats}, ${transaction.needsReview}, ${transaction.toImportKey}"""

  /**
    * Transactions `t` touching one of `budgetAccountIds`. Splits are matched by joining on this
    * too, not by listing ids.
    */
  private def touching(budgetAccountIds: List[BudgetAccountId]): Frag =
    sql"(t.account_id = ANY($budgetAccountIds) OR t.to_account_id = ANY($budgetAccountIds))"

  /**
    * All that is asked but the amounts. The note and the tags of a transfer from an account that
    * the user can't see must not be found, see `Transaction.seenBy`.
    */
  private def matching(transactionQuery: TransactionQuery): Frag = {
    val open =
      sql"(t.owner_id = ${transactionQuery.user} OR t.account_id = ANY(${transactionQuery.visible}))"
    def tagged(tagIds: List[TagId]) =
      sql"""($open AND (t.tags && $tagIds OR EXISTS (
              SELECT 1 FROM budget.transaction_splits s WHERE s.transaction_id = t.id AND s.tags && $tagIds)))"""
    val conditions = List(
      transactionQuery.category.map(c =>
        sql"""(t.category_id = $c OR EXISTS (
              SELECT 1 FROM budget.transaction_splits s WHERE s.transaction_id = t.id AND s.category_id = $c))"""
      ),
      Option.when(transactionQuery.tags.nonEmpty)(tagged(transactionQuery.tags)),
      Option.when(transactionQuery.excludedTags.nonEmpty)(
        sql"NOT ${tagged(transactionQuery.excludedTags)}"
      ),
      transactionQuery.search.map { transactionSearch =>
        // The same small letters on every server, whatever the language of its database
        def has(column: SqlLiteral) =
          sql"strpos(lower($column COLLATE pg_unicode_fast), lower(${transactionSearch.text} COLLATE pg_unicode_fast)) > 0"
        val amount = transactionSearch.amountMinor.fold(sql"false")(a =>
          sql"(t.amount_minor = $a OR coalesce(t.to_amount_minor = $a, false))"
        )
        sql"(${has(SqlLiteral("t.title"))} OR ($open AND t.note IS NOT NULL AND ${has(SqlLiteral("t.note"))}) OR $amount)"
      }
    ).flatten
    conditions.foldLeft(
      sql"${touching(transactionQuery.budgetAccounts)} AND t.tx_date BETWEEN ${transactionQuery.period.from} AND ${transactionQuery.period.to}"
    )((all, one) => sql"$all AND $one")
  }

  /**
    * The limits hold in the currency of the account that a transaction left, or where `converted`
    * has some for that account, in the one asked for.
    */
  private def amounts(transactionQuery: TransactionQuery): Frag = {
    val convertedAccountIds =
      transactionQuery.converted.flatMap((budgetAccountIds, _) => budgetAccountIds)
    val minimumMinor          = transactionQuery.min.getOrElse(0L)
    val maximumMinor          = transactionQuery.max.getOrElse(Long.MaxValue)
    val accountCurrencyFilter =
      sql"""(t.account_id <> ALL($convertedAccountIds)
             AND t.amount_minor BETWEEN $minimumMinor AND $maximumMinor)"""
    transactionQuery.converted.foldLeft(accountCurrencyFilter) {
      case (either, (budgetAccountIds, amountLimits)) =>
        sql"""$either OR (t.account_id = ANY($budgetAccountIds) AND t.amount_minor
              BETWEEN (${amountLimits.lowest})[width_bucket(t.tx_date, ${amountLimits.starts})]
                  AND (${amountLimits.highest})[width_bucket(t.tx_date, ${amountLimits.starts})])"""
    } match {
      case all => sql"($all)"
    }
  }

  private def writeSplits(transaction: Transaction)(using DbCon): Unit = {
    val _ =
      sql"DELETE FROM budget.transaction_splits WHERE transaction_id = ${transaction.id}".update
        .run()
    transaction.splits.zipWithIndex.foreach { (split, i) =>
      val position = i + 1
      sql"""INSERT INTO budget.transaction_splits (transaction_id, position, category_id, amount_minor, note, tags, refund_of)
            VALUES (${transaction.id}, $position, $split)""".update.run()
    }
  }

  /**
    * Inserts `transaction` unless the recurring transaction occurrence or import key is already
    * recorded; `None` if it was. Runs in the caller's transaction, so its splits commit with it.
    */
  def insertIfNew(transaction: Transaction)(using DbTx): Option[Transaction] = {
    sql"INSERT INTO budget.transactions ($Columns) VALUES (${values(transaction)}) ON CONFLICT DO NOTHING RETURNING ${saved(transaction)}"
      .returning[Transaction]
      .run()
      .headOption
      .map { savedTransaction =>
        writeSplits(transaction)
        savedTransaction
      }
  }

  /**
    * Inserts the payments of recurring transactions, which are new and have no splits, except those
    * already recorded; answers how many were new. Runs in the caller's transaction.
    */
  def insertPayments(payments: List[Transaction])(using DbTx): Int =
    batchUpdate(payments) { payment =>
      sql"INSERT INTO budget.transactions ($Columns) VALUES (${values(payment)}) ON CONFLICT DO NOTHING".update
    } match {
      case BatchUpdateResult.Success(inserted) => inserted.toInt
      // No counts: only when the driver rewrites the statements of a batch, which is off
      case _ => payments.size
    }

  val layer: URLayer[UserDatabase, TransactionRepository] = ZLayer.derive[TransactionRepository]

}
