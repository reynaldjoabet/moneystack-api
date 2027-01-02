package moneystack.repository.portfolio

import java.time.LocalDate

import zio.*

import moneystack.model.error.PortfolioError
import moneystack.model.portfolio.*
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Activities are user records: editable and deletable, unlike ledger entries.
  */
final class ActivityRepository(database: UserDatabase) {

  /**
    * Changes the activities of `investmentAccountId` with `write`, if `check` allows it for those
    * that are there now. Of two changes at the same moment, the second one waits and then sees the
    * first: otherwise two sales could each find enough shares for itself, and not for both. When
    * `write` refuses, nothing of it stays.
    */
  def change[A](user: Subject, investmentAccountId: InvestmentAccountId)(
      check: List[Activity] => DbTx ?=> Either[PortfolioError, Unit]
  )(write: DbTx ?=> Either[PortfolioError, A]): IO[PortfolioError, A] =
    database.transactOrRollbackAs(user) {
      val _ =
        sql"SELECT id FROM portfolio.accounts WHERE id = $investmentAccountId FOR NO KEY UPDATE"
          .query[InvestmentAccountId]
          .run()
      check(ActivityRepository.findByAccounts(List(investmentAccountId))).flatMap(_ => write)
    }

  /**
    * The newest `limit` of those dated `from` to `to`, newest first.
    */
  def between(
      user: Subject,
      investmentAccountIds: List[InvestmentAccountId],
      from: LocalDate,
      to: LocalDate,
      limit: Int
  ): UIO[List[Activity]] =
    if (investmentAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT ${ActivityRepository.Columns} FROM portfolio.activities
              WHERE account_id = ANY($investmentAccountIds) AND activity_date BETWEEN $from AND $to
              ORDER BY activity_date DESC, created_at DESC, id DESC LIMIT $limit"""
          .query[Activity]
          .run()
          .toList
      )

  /**
    * The activity, if it is in one of `accountIds`.
    */
  def find(
      user: Subject,
      activityId: ActivityId,
      accountIds: List[InvestmentAccountId]
  ): UIO[Option[Activity]] =
    if (accountIds.isEmpty) ZIO.none
    else
      database.readAs(user)(
        sql"SELECT ${ActivityRepository.Columns} FROM portfolio.activities WHERE id = $activityId AND account_id = ANY($accountIds)"
          .query[Activity]
          .run()
          .headOption
      )

  def forAccounts(
      user: Subject,
      investmentAccountIds: List[InvestmentAccountId]
  ): UIO[List[Activity]] =
    if (investmentAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(ActivityRepository.findByAccounts(investmentAccountIds))

  /**
    * Only the dividends and interest.
    */
  def incomeForAccounts(
      user: Subject,
      investmentAccountIds: List[InvestmentAccountId]
  ): UIO[List[Activity]] =
    if (investmentAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT ${ActivityRepository.Columns} FROM portfolio.activities
              WHERE account_id = ANY($investmentAccountIds)
                AND kind IN (${ActivityType.Dividend}, ${ActivityType.Interest})
              ORDER BY activity_date, created_at, id""".query[Activity].run().toList
      )

}

object ActivityRepository {

  private val Columns = SqlLiteral(
    """id, account_id, asset_id, kind, activity_date, quantity, unit_price, amount, fee, currency, external,
       counter_account_id, note, import_key, created_at"""
  )

  private def findByAccounts(accountIds: List[InvestmentAccountId])(using DbCon): List[Activity] =
    sql"SELECT $Columns FROM portfolio.activities WHERE account_id = ANY($accountIds) ORDER BY activity_date, created_at, id"
      .query[Activity]
      .run()
      .toList

  // For `change`

  def insert(activity: Activity)(using DbTx): Activity =
    sql"INSERT INTO portfolio.activities ($Columns) VALUES ($activity) RETURNING $Columns"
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
        batchUpdate(activities)(a => sql"""INSERT INTO portfolio.activities ($Columns) VALUES ($a)
              ON CONFLICT (account_id, import_key) DO NOTHING""".update)
      val ids = activities.map(_.id)
      sql"SELECT $Columns FROM portfolio.activities WHERE id = ANY($ids) ORDER BY activity_date, created_at, id"
        .query[Activity]
        .run()
        .toList
    }

  def replace(activity: Activity)(using DbTx): Option[Activity] =
    sql"""UPDATE portfolio.activities SET ($Columns) = ($activity)
          WHERE id = ${activity.id} AND account_id = ${activity.accountId} RETURNING $Columns"""
      .returning[Activity]
      .run()
      .headOption

  def delete(activityId: ActivityId, investmentAccountId: InvestmentAccountId)(using
      DbTx
  ): Boolean =
    sql"DELETE FROM portfolio.activities WHERE id = $activityId AND account_id = $investmentAccountId".update
      .run() > 0

  val layer: URLayer[UserDatabase, ActivityRepository] = ZLayer.derive[ActivityRepository]

}
