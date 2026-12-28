package moneystack.repository.portfolio

import zio.*

import moneystack.model.portfolio.*
import moneystack.repository.portfolio.PortfolioColumnCodecs.given
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Investment accounts and the balance snapshots of balance-tracked ones. Reads are scoped to an
  * owner.
  */
final class InvestmentAccountRepository(database: CommonDatabase) {

  private val Cols = SqlLiteral(
    "id, owner_id, name, kind, tracking, currency, account_group, active, created_at"
  )

  def create(investmentAccount: InvestmentAccount): UIO[InvestmentAccount] =
    database.run(
      sql"INSERT INTO portfolio.accounts ($Cols) VALUES ($investmentAccount) RETURNING $Cols"
        .returning[InvestmentAccount]
        .run()
        .head
    )

  def list(owner: Subject): UIO[List[InvestmentAccount]] =
    database.run(
      sql"SELECT $Cols FROM portfolio.accounts WHERE owner_id = $owner ORDER BY name"
        .query[InvestmentAccount]
        .run()
        .toList
    )

  def setActive(
      owner: Subject,
      investmentAccountId: InvestmentAccountId,
      active: Boolean
  ): UIO[Option[InvestmentAccount]] =
    database.run(
      sql"UPDATE portfolio.accounts SET active = $active WHERE id = $investmentAccountId AND owner_id = $owner RETURNING $Cols"
        .returning[InvestmentAccount]
        .run()
        .headOption
    )

  def upsertSnapshot(balanceSnapshot: BalanceSnapshot): UIO[Unit] =
    database
      .run(
        sql"""INSERT INTO portfolio.balance_snapshots (account_id, snapshot_date, balance, invested) VALUES ($balanceSnapshot)
            ON CONFLICT (account_id, snapshot_date) DO UPDATE SET balance = EXCLUDED.balance, invested = EXCLUDED.invested""".update
          .run()
      )
      .unit

  def snapshots(investmentAccountIds: List[InvestmentAccountId]): UIO[List[BalanceSnapshot]] =
    if (investmentAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.run(
        sql"""SELECT account_id, snapshot_date, balance, invested FROM portfolio.balance_snapshots
              WHERE account_id = ANY($investmentAccountIds) ORDER BY snapshot_date"""
          .query[BalanceSnapshot]
          .run()
          .toList
      )

}

object InvestmentAccountRepository {

  val layer: URLayer[CommonDatabase, InvestmentAccountRepository] =
    ZLayer.derive[InvestmentAccountRepository]

}
