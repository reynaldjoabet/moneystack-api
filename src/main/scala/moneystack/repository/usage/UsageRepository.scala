package moneystack.repository.usage

import zio.*

import com.augustnagro.magnum.*
import moneystack.model.usage.StorageUnits
import moneystack.repository.ColumnCodecs.given
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject

/**
  * How much a user has stored. The reports read all of it into memory, so without a limit one user
  * could take that of the whole server.
  */
final class UsageRepository(database: CommonDatabase) {

  /**
    * The weights are what a row costs when it is read and worked on, compared with a transaction. A
    * long text counts like a row for each 1000 bytes.
    */
  def storedBy(user: Subject): UIO[StorageUnits] =
    database
      .run(
        sql"""
          WITH wallet AS (SELECT id FROM budget.wallets WHERE owner_id = $user),
               account AS (SELECT id FROM portfolio.accounts WHERE owner_id = $user),
               asset AS (SELECT id FROM portfolio.alt_assets WHERE owner_id = $user),
               liability AS (SELECT id FROM portfolio.liabilities WHERE owner_id = $user)
          SELECT coalesce(sum(units), 0)::int8 FROM (
            SELECT count(*) * 100 AS units FROM wallet
            UNION ALL SELECT count(*) * 100 FROM account
            UNION ALL SELECT count(*) * 100 FROM asset
            UNION ALL SELECT count(*) * 100 FROM liability
            UNION ALL SELECT count(*) + coalesce(sum(octet_length(note)), 0) / 1000
              FROM budget.transactions WHERE wallet_id IN (SELECT id FROM wallet)
            UNION ALL SELECT count(*) + coalesce(sum(octet_length(s.note)), 0) / 1000
              FROM budget.transaction_splits s JOIN budget.transactions t ON t.id = s.transaction_id
              WHERE t.wallet_id IN (SELECT id FROM wallet)
            UNION ALL SELECT count(*) + coalesce(sum(pg_column_size(data)), 0) / 1000
              FROM budget.transaction_trash WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM budget.transfer_rejections WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM budget.imports WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 FROM budget.categories WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 + coalesce(sum(cardinality(aliases)), 0) * 10
              FROM budget.payees WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 FROM budget.tags WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 FROM budget.objectives WHERE owner_id = $user
            UNION ALL SELECT count(*) * 50 FROM budget.schedules WHERE owner_id = $user
            UNION ALL SELECT count(*) * 50 FROM budget.budgets WHERE owner_id = $user
            UNION ALL SELECT count(*) * 50 + coalesce(sum(octet_length(conditions) + octet_length(actions)), 0) / 100
              FROM budget.rules WHERE owner_id = $user
            UNION ALL SELECT count(*) + coalesce(sum(octet_length(note)), 0) / 1000
              FROM portfolio.activities WHERE account_id IN (SELECT id FROM account)
            UNION ALL SELECT count(*) FROM portfolio.balance_snapshots WHERE account_id IN (SELECT id FROM account)
            UNION ALL SELECT count(*) FROM portfolio.alt_valuations WHERE asset_id IN (SELECT id FROM asset)
            UNION ALL SELECT count(*) FROM portfolio.liability_statements WHERE liability_id IN (SELECT id FROM liability)
            UNION ALL SELECT count(*) FROM portfolio.loan_payments WHERE liability_id IN (SELECT id FROM liability)
            UNION ALL SELECT count(*) FROM portfolio.allocation_targets WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM portfolio.watchlist WHERE owner_id = $user
            UNION ALL SELECT count(*) * 100 FROM portfolio.goals WHERE owner_id = $user
            UNION ALL SELECT count(*) * 100 FROM portfolio.contribution_limits WHERE owner_id = $user
          ) AS parts""".query[Long].run().head
      )
      .map(StorageUnits.assume(_))

}

object UsageRepository {
  val layer: URLayer[CommonDatabase, UsageRepository] = ZLayer.derive[UsageRepository]
}
