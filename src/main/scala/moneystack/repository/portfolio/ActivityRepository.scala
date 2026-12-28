package moneystack.repository.portfolio

import java.time.LocalDate

import zio.*

import moneystack.model.portfolio.*
import moneystack.repository.portfolio.PortfolioColumnCodecs.given
import resourceserver.infra.CommonDatabase
import com.augustnagro.magnum.*

/**
  * Activities are user records: editable and deletable, unlike ledger entries.
  */
final class ActivityRepository(database: CommonDatabase) {

  /**
    * Changes the activities of `accountId` with `write`, if `check` allows it for those that are
    * there now. Of two changes at the same moment, the second one waits and then sees the first:
    * otherwise two sales could each find enough shares for itself, and not for both. When `write`
    * refuses, nothing of it stays.
    */
  def change[A](accountId: InvestmentAccountId)(
      check: List[Activity] => DbTx ?=> Either[PortfolioError, Unit]
  )(write: DbTx ?=> Either[PortfolioError, A]): IO[PortfolioError, A] =
    database.runOrRollback {
      val _ = sql"SELECT id FROM portfolio.accounts WHERE id = $accountId FOR NO KEY UPDATE"
        .query[InvestmentAccountId]
        .run()
      check(ActivityRepository.of(List(accountId))).flatMap(_ => write)
    }

  /**
    * The newest `limit` of those dated `from` to `to`, newest first.
    */
  def between(
      ids: List[InvestmentAccountId],
      from: LocalDate,
      to: LocalDate,
      limit: Int
  ): UIO[List[Activity]] =
    if (ids.isEmpty) ZIO.succeed(Nil)
    else
      database.run(
        sql"""SELECT ${ActivityRepository.Cols} FROM portfolio.activities
              WHERE account_id = ANY($ids) AND activity_date BETWEEN $from AND $to
              ORDER BY activity_date DESC, created_at DESC, id DESC LIMIT $limit"""
          .query[Activity]
          .run()
          .toList
      )

  /**
    * The activity, if it is in one of `accountIds`.
    */
  def find(id: ActivityId, accountIds: List[InvestmentAccountId]): UIO[Option[Activity]] =
    if (accountIds.isEmpty) ZIO.none
    else
      database.run(
        sql"SELECT ${ActivityRepository.Cols} FROM portfolio.activities WHERE id = $id AND account_id = ANY($accountIds)"
          .query[Activity]
          .run()
          .headOption
      )

  def forAccounts(ids: List[InvestmentAccountId]): UIO[List[Activity]] =
    if (ids.isEmpty) ZIO.succeed(Nil)
    else
      database.run(ActivityRepository.of(ids))

}

object ActivityRepository {

  private val Cols = SqlLiteral(
    """id, account_id, asset_id, kind, activity_date, quantity, unit_price, amount, fee, currency, external,
       counter_account_id, note, import_key, created_at"""
  )

  private def of(accountIds: List[InvestmentAccountId])(using DbCon): List[Activity] =
    sql"SELECT $Cols FROM portfolio.activities WHERE account_id = ANY($accountIds) ORDER BY activity_date, created_at, id"
      .query[Activity]
      .run()
      .toList

  // For `change`

  def insert(activity: Activity)(using DbTx): Activity =
    sql"INSERT INTO portfolio.activities ($Cols) VALUES ($activity) RETURNING $Cols"
      .returning[Activity]
      .run()
      .head

  /**
    * Inserts the rows whose `(account, import key)` is new, in one batch, and answers those
    * inserted. Their ids are new, so reading them back by id finds exactly the inserted ones.
    */
  def insertImported(activities: List[Activity])(using DbTx): List[Activity] =
    if (activities.isEmpty) Nil
    else {
      val _ =
        batchUpdate(activities)(a => sql"""INSERT INTO portfolio.activities ($Cols) VALUES ($a)
              ON CONFLICT (account_id, import_key) DO NOTHING""".update)
      val ids = activities.map(_.id)
      sql"SELECT $Cols FROM portfolio.activities WHERE id = ANY($ids) ORDER BY activity_date, created_at, id"
        .query[Activity]
        .run()
        .toList
    }

  def replace(activity: Activity)(using DbTx): Option[Activity] =
    sql"""UPDATE portfolio.activities SET ($Cols) = ($activity)
          WHERE id = ${activity.id} AND account_id = ${activity.accountId} RETURNING $Cols"""
      .returning[Activity]
      .run()
      .headOption

  def delete(id: ActivityId, accountId: InvestmentAccountId)(using DbTx): Boolean =
    sql"DELETE FROM portfolio.activities WHERE id = $id AND account_id = $accountId".update
      .run() > 0

  val layer: URLayer[CommonDatabase, ActivityRepository] = ZLayer.derive[ActivityRepository]

}
