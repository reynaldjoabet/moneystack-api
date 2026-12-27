package moneystack.repository.portfolio

import zio.*

import moneystack.infra.CommonDatabase
import moneystack.model.portfolio.*
import moneystack.repository.portfolio.PortfolioColumnCodecs.given
import com.augustnagro.magnum.*

/**
  * Activities are user records: editable and deletable, unlike ledger entries.
  */
final class ActivityRepository(database: CommonDatabase) {

  private val Cols = SqlLiteral(
    """id, account_id, asset_id, kind, activity_date, quantity, unit_price, amount, fee, currency, external,
       counter_account_id, note, import_key, created_at"""
  )

  def insert(a: Activity): UIO[Activity] =
    database.run(
      sql"INSERT INTO portfolio.activities ($Cols) VALUES ($a) RETURNING $Cols"
        .returning[Activity]
        .run()
        .head
    )

  /**
    * Inserts the rows whose `(account, import key)` is new, in one batch and one transaction, and
    * answers those inserted. Their ids are new, so reading them back by id finds exactly the
    * inserted ones.
    */
  def insertImported(as: List[Activity]): UIO[List[Activity]] =
    if (as.isEmpty) ZIO.succeed(Nil)
    else
      database.runInTransaction {
        val _ = batchUpdate(as)(a => sql"""INSERT INTO portfolio.activities ($Cols) VALUES ($a)
                ON CONFLICT (account_id, import_key) DO NOTHING""".update)
        val ids = as.map(_.id)
        sql"SELECT $Cols FROM portfolio.activities WHERE id = ANY($ids) ORDER BY activity_date, created_at, id"
          .query[Activity]
          .run()
          .toList
      }

  def replace(a: Activity): UIO[Option[Activity]] =
    database.run(
      sql"""UPDATE portfolio.activities SET ($Cols) = ($a)
            WHERE id = ${a.id} AND account_id = ${a.accountId} RETURNING $Cols"""
        .returning[Activity]
        .run()
        .headOption
    )

  def delete(id: ActivityId, account: InvestmentAccountId): UIO[Boolean] =
    database.run(
      sql"DELETE FROM portfolio.activities WHERE id = $id AND account_id = $account".update
        .run() > 0
    )

  def forAccounts(ids: List[InvestmentAccountId]): UIO[List[Activity]] =
    if (ids.isEmpty) ZIO.succeed(Nil)
    else
      database.run(
        sql"SELECT $Cols FROM portfolio.activities WHERE account_id = ANY($ids) ORDER BY activity_date, created_at, id"
          .query[Activity]
          .run()
          .toList
      )

}

object ActivityRepository {
  val layer: URLayer[CommonDatabase, ActivityRepository] = ZLayer.derive[ActivityRepository]
}
