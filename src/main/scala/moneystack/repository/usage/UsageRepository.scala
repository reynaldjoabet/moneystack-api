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
    * long text counts like a row for each 1000 bytes, and a list of ids for each 10 of them.
    *
    * `= ANY(ARRAY(...))` reads all transactions at once, where `IN (SELECT ...)` went through the
    * index again for each account.
    */
  def storedBy(user: Subject): UIO[StorageUnits] =
    database
      .connect(
        sql"""
          WITH budget_account AS (SELECT id FROM budget.accounts WHERE owner_id = $user),
               investment_account AS (SELECT id FROM portfolio.accounts WHERE owner_id = $user),
               asset AS (SELECT id FROM portfolio.alt_assets WHERE owner_id = $user),
               own_asset AS (SELECT asset_id FROM portfolio.own_assets WHERE owner_id = $user),
               venture_deal AS (SELECT id FROM portfolio.venture_deals WHERE owner_id = $user),
               liability AS (SELECT id FROM portfolio.liabilities WHERE owner_id = $user)
          SELECT coalesce(sum(units), 0)::int8 FROM (
            SELECT count(*) * 100 AS units FROM budget_account
            UNION ALL SELECT count(*) FROM budget.merged_accounts WHERE account_id = ANY(ARRAY(SELECT id FROM budget_account))
            UNION ALL SELECT count(*) * 100 FROM investment_account
            UNION ALL SELECT count(*) * 100 FROM asset
            UNION ALL SELECT count(*) * 100 FROM liability
            UNION ALL SELECT count(*) + coalesce(sum(octet_length(note)), 0) / 1000
                             + coalesce(sum(cardinality(tags) + cardinality(excluded_budgets)), 0) / 10
              FROM budget.transactions WHERE account_id = ANY(ARRAY(SELECT id FROM budget_account))
            UNION ALL SELECT count(*) + coalesce(sum(octet_length(s.note)), 0) / 1000
                             + coalesce(sum(cardinality(s.tags)), 0) / 10
              FROM budget.transaction_splits s JOIN budget.transactions t ON t.id = s.transaction_id
              WHERE t.account_id = ANY(ARRAY(SELECT id FROM budget_account))
            UNION ALL SELECT count(*) + coalesce(sum(pg_column_size(data)), 0) / 1000
              FROM budget.transaction_trash WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM budget.attachments WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 FROM budget.bank_connections WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM budget.connected_bank_accounts b
              JOIN budget.bank_connections c ON c.id = b.bank_connection_id WHERE c.owner_id = $user
            UNION ALL SELECT count(*) / 10 FROM budget.loaded_bank_transactions l
              JOIN budget.connected_bank_accounts b ON b.id = l.connected_bank_account_id
              JOIN budget.bank_connections c ON c.id = b.bank_connection_id WHERE c.owner_id = $user
            UNION ALL SELECT count(*) FROM budget.transfer_rejections WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM budget.imports WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 + coalesce(sum(cardinality(default_tags)), 0) / 10
              FROM budget.categories WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 + coalesce(sum(cardinality(aliases)), 0) * 10
              FROM budget.payees WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 FROM budget.tags WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 + coalesce(sum(octet_length(note)), 0) / 1000 + coalesce(sum(cardinality(tags)), 0) / 10
              FROM budget.transaction_templates WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 FROM budget.objectives WHERE owner_id = $user
            UNION ALL SELECT count(*) * 50 FROM budget.recurring_transactions WHERE owner_id = $user
            UNION ALL SELECT count(*) * 10 FROM budget.rejected_recurring_transactions WHERE owner_id = $user
            UNION ALL SELECT count(*) * 50 + coalesce(sum(cardinality(account_ids) + cardinality(category_ids)
                                                          + cardinality(excluded_category_ids)), 0) / 10
              FROM budget.budgets WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM budget.category_limits l JOIN budget.budgets b ON b.id = l.budget_id
              WHERE b.owner_id = $user
            UNION ALL SELECT count(*) + coalesce(sum(octet_length(p.note)), 0) / 1000
              FROM budget.budget_periods p JOIN budget.budgets b ON b.id = p.budget_id WHERE b.owner_id = $user
            UNION ALL SELECT count(*) * 50 + coalesce(sum(octet_length(conditions) + octet_length(actions)), 0) / 100
              FROM budget.rules WHERE owner_id = $user
            UNION ALL SELECT count(*) + coalesce(sum(octet_length(note)), 0) / 1000
              FROM portfolio.activities WHERE account_id IN (SELECT id FROM investment_account)
            UNION ALL SELECT count(*) FROM portfolio.balance_snapshots
              WHERE account_id IN (SELECT id FROM investment_account)
            UNION ALL SELECT count(*) FROM portfolio.alt_valuations WHERE asset_id IN (SELECT id FROM asset)
            UNION ALL SELECT count(*) FROM portfolio.liability_statements WHERE liability_id IN (SELECT id FROM liability)
            UNION ALL SELECT count(*) FROM portfolio.loan_payments WHERE liability_id IN (SELECT id FROM liability)
            UNION ALL SELECT count(*) * 10 FROM portfolio.venture_platforms WHERE owner_id = $user
            UNION ALL SELECT count(*) * 100 FROM venture_deal
            UNION ALL SELECT count(*) + coalesce(sum(octet_length(notes)), 0) / 1000
              FROM portfolio.venture_events WHERE deal_id IN (SELECT id FROM venture_deal)
            UNION ALL SELECT count(*) * 10 FROM own_asset
            UNION ALL SELECT count(*) FROM portfolio.quotes WHERE asset_id IN (SELECT asset_id FROM own_asset)
            UNION ALL SELECT count(*) FROM portfolio.price_sources WHERE asset_id IN (SELECT asset_id FROM own_asset)
            UNION ALL SELECT count(*) FROM portfolio.classifications
              WHERE asset_id IN (SELECT asset_id FROM own_asset)
            UNION ALL SELECT count(*) FROM portfolio.allocation_targets WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM portfolio.watchlist WHERE owner_id = $user
            UNION ALL SELECT count(*) FROM portfolio.price_alerts WHERE owner_id = $user
            UNION ALL SELECT count(*) * 100 FROM portfolio.goals WHERE owner_id = $user
            UNION ALL SELECT count(*) * 100 FROM portfolio.contribution_limits WHERE owner_id = $user
          ) AS parts""".query[Long].run().head
      )
      .map(StorageUnits.assume(_))

}

object UsageRepository {
  val layer: URLayer[CommonDatabase, UsageRepository] = ZLayer.derive[UsageRepository]
}
