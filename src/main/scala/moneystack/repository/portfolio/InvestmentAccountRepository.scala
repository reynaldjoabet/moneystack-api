package moneystack.repository.portfolio

import zio.*

import moneystack.model.portfolio.*
import moneystack.repository.codecs.given
import moneystack.repository.codecs.portfolio.given
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Investment accounts and the balance snapshots of balance-tracked ones. Reads are scoped to an
  * owner.
  */
final class InvestmentAccountRepository(database: UserDatabase) {

  private val Columns = SqlLiteral(
    "id, owner_id, name, kind, tracking, currency, account_group, active, created_at"
  )

  def create(investmentAccount: InvestmentAccount): UIO[InvestmentAccount] =
    database.transactAs(investmentAccount.ownerId)(
      sql"INSERT INTO portfolio.accounts ($Columns) VALUES ($investmentAccount) RETURNING $Columns"
        .returning[InvestmentAccount]
        .run()
        .head
    )

  def list(owner: Subject): UIO[List[InvestmentAccount]] =
    database.readAs(owner)(
      sql"SELECT $Columns FROM portfolio.accounts WHERE owner_id = $owner ORDER BY name"
        .query[InvestmentAccount]
        .run()
        .toList
    )

  def setActive(
      owner: Subject,
      investmentAccountId: InvestmentAccountId,
      active: Boolean
  ): UIO[Option[InvestmentAccount]] =
    database.transactAs(owner)(
      sql"UPDATE portfolio.accounts SET active = $active WHERE id = $investmentAccountId AND owner_id = $owner RETURNING $Columns"
        .returning[InvestmentAccount]
        .run()
        .headOption
    )

  def upsertSnapshot(user: Subject, balanceSnapshot: BalanceSnapshot): UIO[Unit] =
    database
      .transactAs(user)(
        sql"""INSERT INTO portfolio.balance_snapshots (account_id, snapshot_date, balance, invested) VALUES ($balanceSnapshot)
            ON CONFLICT (account_id, snapshot_date) DO UPDATE SET balance = EXCLUDED.balance, invested = EXCLUDED.invested""".update
          .run()
      )
      .unit

  def snapshots(
      user: Subject,
      investmentAccountIds: List[InvestmentAccountId]
  ): UIO[List[BalanceSnapshot]] =
    if (investmentAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT account_id, snapshot_date, balance, invested FROM portfolio.balance_snapshots
              WHERE account_id = ANY($investmentAccountIds)"""
          .query[BalanceSnapshot]
          .run()
          .toList
      )

}

object InvestmentAccountRepository {

  val layer: URLayer[UserDatabase, InvestmentAccountRepository] =
    ZLayer.derive[InvestmentAccountRepository]

}
