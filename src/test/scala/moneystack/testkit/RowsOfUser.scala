package moneystack.testkit

import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID

import zio.UIO

import com.augustnagro.magnum.*
import resourceserver.testkit.TestDatabase

/**
  * A user with at least one row in every table that holds something of users, for tests that must
  * not miss a table.
  */
final case class RowsOfUser(user: String) {

  /**
    * The id of the row of this user that has this name below.
    */
  def id(name: String): UUID = UUID.nameUUIDFromBytes(s"$user $name".getBytes(UTF_8))

  def insertInto(testDatabase: TestDatabase): UIO[Unit] =
    testDatabase.transact(
      statements.foreach { statement =>
        val _ = Frag(statement, Nil, FragWriter.empty).update.run()
      }
    )

  private def statements: List[String] = {
    def uuid(name: String): String = s"'${id(name)}'"
    val key                        = "k" * 87
    List(
      s"INSERT INTO budget.accounts (id, owner_id, name, kind, currency) VALUES (${uuid("budget account")}, '$user', 'A', 'cash', 'USD'), (${uuid("savings")}, '$user', 'B', 'savings', 'USD')",
      s"INSERT INTO budget.account_shares (account_id, user_id) VALUES (${uuid("budget account")}, 'friend of $user')",
      s"INSERT INTO budget.account_invitations (account_id, user_id) VALUES (${uuid("budget account")}, 'guest of $user')",
      s"INSERT INTO budget.merged_accounts (merged_id, account_id, merged_at) VALUES (${uuid("merged")}, ${uuid("budget account")}, now())",
      s"INSERT INTO budget.categories (id, owner_id, name, kind) VALUES (${uuid("parent category")}, '$user', 'P', 'expense')",
      s"INSERT INTO budget.categories (id, owner_id, name, kind, parent_id) VALUES (${uuid("category")}, '$user', 'C', 'expense', ${uuid("parent category")})",
      s"INSERT INTO budget.payees (id, owner_id, name, default_category_id) VALUES (${uuid("payee")}, '$user', 'P', ${uuid("category")})",
      s"INSERT INTO budget.tags (id, owner_id, name) VALUES (${uuid("tag")}, '$user', 'T')",
      s"INSERT INTO budget.objectives (id, owner_id, kind, name, target_minor, currency) VALUES (${uuid("objective")}, '$user', 'goal', 'O', 1, 'USD')",
      s"INSERT INTO budget.recurring_transactions (id, owner_id, kind, title, account_id, tx_kind, amount_minor, category_id, frequency, start_date) VALUES (${uuid("recurring transaction")}, '$user', 'bill', 'R', ${uuid("budget account")}, 'expense', 1, ${uuid("category")}, 'monthly', '2026-01-01')",
      s"INSERT INTO budget.rejected_recurring_transactions (id, owner_id, account_id, tx_kind, title, amount_minor, created_at) VALUES (${uuid("rejected")}, '$user', ${uuid("budget account")}, 'expense', 'R', 1, now())",
      s"INSERT INTO budget.transactions (id, owner_id, account_id, kind, amount_minor, tx_date, title, note, category_id, payee_id, objective_id, created_by) VALUES (${uuid("transaction")}, '$user', ${uuid("budget account")}, 'expense', 5, '2026-01-02', 'T', 'note', ${uuid("category")}, ${uuid("payee")}, ${uuid("objective")}, '$user')",
      s"INSERT INTO budget.transactions (id, owner_id, account_id, kind, amount_minor, tx_date, title, refund_of, created_by) VALUES (${uuid("income")}, '$user', ${uuid("budget account")}, 'income', 5, '2026-01-03', 'I', ${uuid("transaction")}, '$user')",
      s"INSERT INTO budget.transactions (id, owner_id, account_id, kind, amount_minor, tx_date, title, to_account_id, created_by) VALUES (${uuid("transfer")}, '$user', ${uuid("budget account")}, 'transfer', 5, '2026-01-03', 'M', ${uuid("savings")}, '$user')",
      s"INSERT INTO budget.transaction_splits (transaction_id, position, category_id, amount_minor) VALUES (${uuid("transaction")}, 0, ${uuid("category")}, 5)",
      s"INSERT INTO budget.transfer_rejections (expense_id, income_id, owner_id, created_at) VALUES (${uuid("transaction")}, ${uuid("income")}, '$user', now())",
      s"INSERT INTO budget.transaction_trash (id, owner_id, account_id, data) VALUES (${uuid("trashed")}, '$user', ${uuid("budget account")}, '{}')",
      s"INSERT INTO budget.transaction_templates (id, owner_id, name, account_id, kind, title, created_at) VALUES (${uuid("template")}, '$user', 'T', ${uuid("budget account")}, 'expense', 'T', now())",
      s"INSERT INTO budget.attachments (id, owner_id, transaction_id, file_name, media_type, size_bytes, created_at, stored_at) VALUES (${uuid("attachment")}, '$user', ${uuid("transaction")}, 'a.pdf', 'application/pdf', 3, now(), now())",
      s"INSERT INTO budget.budgets (id, owner_id, name, amount_minor, currency, recurrence, start_date) VALUES (${uuid("budget")}, '$user', 'B', 1, 'USD', 'monthly', '2026-01-01')",
      s"INSERT INTO budget.budget_periods (budget_id, period_start, note) VALUES (${uuid("budget")}, '2026-01-01', 'N')",
      s"INSERT INTO budget.category_limits (budget_id, category_id, amount_minor) VALUES (${uuid("budget")}, ${uuid("category")}, 1)",
      s"INSERT INTO budget.rules (id, owner_id, name, position, conditions, actions) VALUES (${uuid("rule")}, '$user', 'R', 0, '[]', '[]')",
      s"INSERT INTO budget.imports (id, owner_id, account_id, rows, imported, duplicates) VALUES (${uuid("import")}, '$user', ${uuid("budget account")}, 1, 1, 0)",
      s"INSERT INTO budget.import_transactions (import_id, transaction_id) VALUES (${uuid("import")}, ${uuid("transaction")})",
      s"INSERT INTO budget.bank_connections (id, owner_id, provider, name, encrypted_tokens, created_at, next_sync_at) VALUES (${uuid("bank connection")}, '$user', 'simplefin', 'B', 'x', now(), now() + interval '1 year')",
      s"INSERT INTO budget.connected_bank_accounts (id, bank_connection_id, provider_account_id, name, currency, account_id) VALUES (${uuid("connected bank account")}, ${uuid("bank connection")}, 'a', 'B', 'USD', ${uuid("budget account")})",
      s"INSERT INTO budget.loaded_bank_transactions (connected_bank_account_id, provider_transaction_id) VALUES (${uuid("connected bank account")}, 't')",
      s"INSERT INTO portfolio.accounts (id, owner_id, name, kind, tracking, currency) VALUES (${uuid("investment account")}, '$user', 'A', 'brokerage', 'activities', 'USD')",
      s"INSERT INTO portfolio.assets (id, symbol, name, kind, currency) VALUES (${uuid("asset")}, '${id("asset").toString.replace("-", "")}', 'A', 'equity', 'USD')",
      s"INSERT INTO portfolio.own_assets (asset_id, owner_id, symbol) VALUES (${uuid("asset")}, '$user', 'MINE')",
      s"INSERT INTO portfolio.asset_authors (asset_id, owner_id, added_at) VALUES (${uuid("asset")}, '$user', now())",
      s"INSERT INTO portfolio.quotes (asset_id, quote_date, close) VALUES (${uuid("asset")}, '2026-01-02', 5)",
      s"INSERT INTO portfolio.classifications (asset_id, taxonomy, category, weight_bps) VALUES (${uuid("asset")}, 'region', 'X', 100)",
      s"INSERT INTO portfolio.price_sources (asset_id, provider, provider_symbol, since) VALUES (${uuid("asset")}, 'yahoo', 'X', '2026-01-01')",
      s"INSERT INTO portfolio.activities (id, account_id, asset_id, kind, activity_date, currency) VALUES (${uuid("activity")}, ${uuid("investment account")}, ${uuid("asset")}, 'buy', '2026-01-02', 'USD')",
      s"INSERT INTO portfolio.balance_snapshots (account_id, snapshot_date, balance) VALUES (${uuid("investment account")}, '2026-01-02', 5)",
      s"INSERT INTO portfolio.allocation_targets (id, owner_id, taxonomy, category, weight_bps) VALUES (${uuid("target")}, '$user', 'region', 'X', 100)",
      s"INSERT INTO portfolio.contribution_limits (id, owner_id, name, contribution_year, limit_amount, currency) VALUES (${uuid("limit")}, '$user', 'L', 2026, 1, 'USD')",
      s"INSERT INTO portfolio.contribution_limit_accounts (limit_id, account_id) VALUES (${uuid("limit")}, ${uuid("investment account")})",
      s"INSERT INTO portfolio.goals (id, owner_id, name, target_amount, currency) VALUES (${uuid("goal")}, '$user', 'G', 1, 'USD')",
      s"INSERT INTO portfolio.goal_funding (goal_id, account_id, share_bps) VALUES (${uuid("goal")}, ${uuid("investment account")}, 100)",
      s"INSERT INTO portfolio.alt_assets (id, owner_id, kind, name, currency, purchase_price, purchase_date) VALUES (${uuid("alt asset")}, '$user', 'real_estate', 'H', 'USD', 1, '2026-01-01')",
      s"INSERT INTO portfolio.alt_valuations (asset_id, valuation_date, value, source) VALUES (${uuid("alt asset")}, '2026-01-02', 5, 'me')",
      s"INSERT INTO portfolio.liabilities (id, owner_id, kind, name, currency, principal, annual_rate, term_months, start_date, secured_by) VALUES (${uuid("liability")}, '$user', 'mortgage', 'L', 'USD', 5, 0, 12, '2026-01-01', ${uuid("alt asset")})",
      s"INSERT INTO portfolio.liability_statements (liability_id, statement_date, balance) VALUES (${uuid("liability")}, '2026-01-02', 5)",
      s"INSERT INTO portfolio.loan_payments (id, liability_id, payment_date, principal, interest, fees, created_at) VALUES (${uuid("loan payment")}, ${uuid("liability")}, '2026-01-02', 1, 0, 0, now())",
      s"INSERT INTO portfolio.venture_platforms (id, owner_id, name, entry_fee_bps, management_fee_bps, carry_bps, hurdle_bps, created_at) VALUES (${uuid("platform")}, '$user', 'P', 0, 0, 0, 0, now())",
      s"INSERT INTO portfolio.venture_deals (id, owner_id, platform_id, name, structure, currency, principal, entry_fee, investment_date, management_fee_bps, carry_bps, hurdle_bps, created_at) VALUES (${uuid("deal")}, '$user', ${uuid("platform")}, 'D', 'single_company', 'USD', 1, 0, '2026-01-01', 0, 0, 0, now())",
      s"INSERT INTO portfolio.venture_events (id, deal_id, kind, event_date, amount, created_at) VALUES (${uuid("event")}, ${uuid("deal")}, 'distribution', '2026-01-02', 1, now())",
      s"INSERT INTO portfolio.watchlist (owner_id, asset_id, added_at) VALUES ('$user', ${uuid("asset")}, now())",
      s"INSERT INTO portfolio.price_alerts (id, owner_id, asset_id, direction, price, created_at) VALUES (${uuid("price alert")}, '$user', ${uuid("asset")}, 'above', 1, now())",
      s"INSERT INTO notification.preferences (user_id, kind, in_app, email, web_push) VALUES ('$user', 'invitation', true, true, true)",
      s"INSERT INTO notification.email_addresses (user_id, email, verified_at, next_attempt_at, requested_at) VALUES ('$user', 'a@example.com', now(), now(), now())",
      s"INSERT INTO notification.push_subscriptions (id, user_id, endpoint, public_key, auth_secret, label, vapid_public_key, created_at) VALUES (${uuid("browser")}, '$user', 'https://push.example/${id("browser")}', '$key', '${"a" * 22}', 'B', '$key', now())",
      s"INSERT INTO notification.notifications (id, user_id, kind, title, deduplication_key, in_app, created_at) VALUES (${uuid("notification")}, '$user', 'invitation', 'N', 'n', true, now())",
      s"INSERT INTO notification.deliveries (notification_id, channel, next_attempt_at) VALUES (${uuid("notification")}, 'email', now() + interval '1 year')",
      s"INSERT INTO request_keys (user_id, request_key, request_hash, created_at, accounting) VALUES ('$user', 'k', sha256('x'), now(), false)"
    )
  }

}

object RowsOfUser {

  /**
    * Those that a policy protects.
    */
  val Schemas: List[String] = List("budget", "portfolio", "notification", "public")

  /**
    * Of everybody, or of nobody, so they have no policy. See the README for why assets are among
    * them.
    */
  val SharedTables: Set[String] = Set(
    "budget.fx_rates",
    "portfolio.fx_rates",
    "portfolio.assets",
    "portfolio.classifications",
    "portfolio.price_sources",
    "portfolio.quotes",
    "used_proof"
  )

}
