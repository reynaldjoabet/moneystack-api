package moneystack.repository.budget

import java.time.Instant

import zio.*

import moneystack.model.budget.*
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import moneystack.repository.UserDatabase
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Import history: what each file or bank connection added, so it can be undone.
  */
final class ImportRepository(database: UserDatabase) {

  /**
    * Inserts those of `transactions` not already recorded (by import key) and, if any were, records
    * them as import `importId` of `rows` rows, all in one transaction. `None` when every row was
    * already there.
    */
  def record(
      importId: ImportId,
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      rows: Int,
      transactions: List[Transaction],
      at: Instant
  ): UIO[Option[ImportRecord]] =
    database.transactAs(owner)(
      ImportRepository.record(importId, owner, budgetAccountId, rows, transactions, at)
    )

  def list(owner: Subject): UIO[List[ImportRecord]] =
    database.readAs(owner)(
      sql"""SELECT i.id, i.account_id, i.rows, i.imported, i.duplicates,
                   (SELECT count(*) FROM budget.import_transactions x WHERE x.import_id = i.id)::int4, i.created_at
            FROM budget.imports i WHERE i.owner_id = $owner ORDER BY i.created_at DESC, i.id LIMIT ${ImportRepository.ListLimit}"""
        .query[ImportRecord]
        .run()
        .toList
    )

  /**
    * Deletes the transactions import `importId` added that are still there, then the import; `None`
    * if `owner` has no such import.
    */
  def undo(owner: Subject, importId: ImportId): UIO[Option[Int]] =
    database.transactAs(owner) {
      // FOR UPDATE, not FOR NO KEY UPDATE: the undo deletes this row.
      sql"SELECT id FROM budget.imports WHERE id = $importId AND owner_id = $owner FOR UPDATE"
        .query[ImportId]
        .run()
        .headOption
        .map { _ =>
          // The import's account is checked too, though its owner is the import's owner already. It is the receiving one
          // for an imported income that became a transfer.
          val deleted = sql"""DELETE FROM budget.transactions t USING budget.import_transactions x, budget.imports i
                            WHERE x.transaction_id = t.id AND x.import_id = i.id AND i.account_id IN (t.account_id, t.to_account_id)
                            AND i.id = $importId""".update.run()
          PostgresDatabase.expectOneRow(
            sql"DELETE FROM budget.imports WHERE id = $importId".update.run()
          )
          deleted
        }
    }

}

object ImportRepository {

  /**
    * Most imports listed.
    */
  val ListLimit = 200

  /**
    * As [[ImportRepository.record]], within a transaction of the caller.
    */
  def record(
      importId: ImportId,
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      rows: Int,
      transactions: List[Transaction],
      at: Instant
  )(using DbTx): Option[ImportRecord] = {
    val addedTransactions = transactions.flatMap(TransactionRepository.insertIfNew)
    Option.when(addedTransactions.nonEmpty) {
      val duplicates = rows - addedTransactions.size
      val imported   = addedTransactions.size
      val _          =
        sql"""INSERT INTO budget.imports (id, owner_id, account_id, rows, imported, duplicates, created_at)
              VALUES ($importId, $owner, $budgetAccountId, $rows, $imported, $duplicates, $at)""".update
          .run()
      val ids = addedTransactions.map(_.id)
      val _   = sql"""INSERT INTO budget.import_transactions (import_id, transaction_id)
                      SELECT $importId, unnest($ids)""".update.run()
      ImportRecord(importId, budgetAccountId, rows, imported, duplicates, imported, at)
    }
  }

  val layer: URLayer[UserDatabase, ImportRepository] = ZLayer.derive[ImportRepository]

}
