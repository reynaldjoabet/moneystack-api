package moneystack.repository.budget

import java.time.Instant

import zio.*

import moneystack.model.budget.*
import moneystack.repository.budget.BudgetColumnCodecs.given
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * CSV import history: what each import added, so it can be undone.
  */
final class ImportRepository(database: CommonDatabase) {

  /**
    * Inserts those of `transactions` not already recorded (by import key) and, if any were, records
    * them as import `importId` of `rows` rows, all in one transaction. `None` when every row was
    * already there.
    */
  def record(
      importId: ImportId,
      owner: Subject,
      walletId: WalletId,
      rows: Int,
      transactions: List[Transaction],
      at: Instant
  ): UIO[Option[ImportRecord]] =
    database.runInTransaction {
      val addedTransactions = transactions.flatMap(TransactionRepository.insertIfNew)
      Option.when(addedTransactions.nonEmpty) {
        val duplicates = rows - addedTransactions.size
        val imported   = addedTransactions.size
        val _          =
          sql"""INSERT INTO budget.imports (id, owner_id, wallet_id, rows, imported, duplicates, created_at)
                      VALUES ($importId, $owner, $walletId, $rows, $imported, $duplicates, $at)""".update
            .run()
        val ids = addedTransactions.map(_.id)
        val _   = sql"""INSERT INTO budget.import_transactions (import_id, transaction_id)
                      SELECT $importId, unnest($ids)""".update.run()
        ImportRecord(importId, walletId, rows, imported, duplicates, imported, at)
      }
    }

  def list(owner: Subject): UIO[List[ImportRecord]] =
    database.run(
      sql"""SELECT i.id, i.wallet_id, i.rows, i.imported, i.duplicates,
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
    database.runInTransaction {
      // FOR UPDATE, not FOR NO KEY UPDATE: the undo deletes this row.
      sql"SELECT id FROM budget.imports WHERE id = $importId AND owner_id = $owner FOR UPDATE"
        .query[ImportId]
        .run()
        .headOption
        .map { _ =>
          // The import's wallet is checked too, though its owner is the import's owner already. It is the receiving one
          // for an imported income that became a transfer.
          val deleted = sql"""DELETE FROM budget.transactions t USING budget.import_transactions x, budget.imports i
                            WHERE x.transaction_id = t.id AND x.import_id = i.id AND i.wallet_id IN (t.wallet_id, t.to_wallet_id)
                            AND i.id = $importId""".update.run()
          CommonDatabase.expectOne(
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

  val layer: URLayer[CommonDatabase, ImportRepository] = ZLayer.derive[ImportRepository]

}
