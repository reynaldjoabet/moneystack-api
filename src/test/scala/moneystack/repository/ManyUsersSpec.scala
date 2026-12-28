package moneystack.repository

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.testkit.{HeavySuite, TestApiServer}
import resourceserver.testkit.TestDatabase

/**
  * That a request of one user costs the same however many others there are: the database finds the
  * rows with an index, and never reads those of everybody.
  */
object ManyUsersSpec extends ZIOSpecDefault {

  private val Scopes =
    "portfolio:read portfolio:write budget:read budget:write notifications:read notifications:write"

  // Of others, in each table. PostgreSQL would read a small table as a whole, which is right
  private val Others = 20000

  private val period = "from=2026-01-01&to=2026-12-31"

  private val reads = List(
    "/portfolio/accounts",
    "/portfolio/assets",
    "/portfolio/assets?after=A",
    "/portfolio/watchlist",
    "/portfolio/price-alerts",
    "/notifications",
    "/notifications/preferences",
    "/notifications/push-subscriptions",
    s"/portfolio/activities?$period",
    "/portfolio/holdings",
    s"/portfolio/history?$period",
    s"/portfolio/performance?$period",
    s"/portfolio/income?$period",
    s"/portfolio/realized?$period",
    "/portfolio/allocation?taxonomy=region",
    "/portfolio/limits",
    "/portfolio/goals",
    "/portfolio/alt-assets",
    "/portfolio/liabilities",
    "/portfolio/liabilities/upcoming",
    "/portfolio/net-worth",
    "/portfolio/venture-platforms",
    "/portfolio/ventures",
    s"/portfolio/net-worth/history?$period",
    "/budget/accounts",
    "/budget/invitations",
    "/budget/categories",
    "/budget/payees",
    "/budget/tags",
    s"/budget/transactions?$period",
    s"/budget/transactions?$period&q=title",
    "/budget/review",
    s"/budget/transfers/suggestions?$period",
    "/budget/transfers/rejected",
    "/budget/rules",
    "/budget/imports",
    "/budget/trash",
    "/budget/budgets",
    "/budget/recurring-transactions",
    "/budget/recurring-transactions/suggestions",
    "/budget/recurring-transactions/rejected",
    "/budget/upcoming",
    s"/budget/calendar?$period",
    "/budget/objectives",
    s"/budget/export?$period",
    s"/budget/insights/summary?$period",
    s"/budget/insights/categories?$period",
    s"/budget/insights/tags?$period",
    "/budget/insights/balances",
    "/budget/bank-connections",
    "/budget/attachments?transaction=00000000-0000-0000-0000-000000000001"
  )

  private def insertOthers(database: TestDatabase): UIO[Unit] = database.transact {
    List(
      "CREATE TEMP TABLE others AS SELECT n, gen_random_uuid() AS id, 'user' || n AS sub FROM generate_series(1, $N) n",
      "INSERT INTO portfolio.accounts (id, owner_id, name, kind, tracking, currency) SELECT id, sub, 'A', 'brokerage', 'activities', 'USD' FROM others",
      "INSERT INTO portfolio.assets (id, symbol, name, kind, currency) SELECT id, replace(id::text, '-', ''), 'A', 'equity', 'USD' FROM others",
      "INSERT INTO portfolio.own_assets (asset_id, owner_id, symbol) SELECT id, sub, 'S' || n FROM others",
      "INSERT INTO portfolio.quotes (asset_id, quote_date, close) SELECT id, '2026-01-02', 1 FROM others",
      "INSERT INTO portfolio.price_sources (asset_id, provider, provider_symbol, since) SELECT id, 'yahoo', 'S' || n, '2026-01-01' FROM others",
      "INSERT INTO portfolio.classifications (asset_id, taxonomy, category, weight_bps) SELECT id, 'region', 'US', 1 FROM others",
      "INSERT INTO portfolio.watchlist (owner_id, asset_id, added_at) SELECT sub, id, now() FROM others",
      "INSERT INTO portfolio.activities (id, account_id, asset_id, kind, activity_date, quantity, unit_price, currency) SELECT id, id, id, 'buy', '2026-01-02', 1, 1, 'USD' FROM others",
      "INSERT INTO portfolio.alt_assets (id, owner_id, kind, name, currency, purchase_price, purchase_date) SELECT id, sub, 'other', 'A', 'USD', 1, '2026-01-01' FROM others",
      "INSERT INTO portfolio.liabilities (id, owner_id, kind, name, currency, principal, annual_rate, term_months, start_date) SELECT id, sub, 'personal', 'L', 'USD', 1, 0, 12, '2026-01-01' FROM others",
      "INSERT INTO portfolio.venture_platforms (id, owner_id, name, entry_fee_bps, management_fee_bps, carry_bps, hurdle_bps, created_at) SELECT id, sub, 'P', 0, 0, 0, 0, now() FROM others",
      "INSERT INTO portfolio.venture_deals (id, owner_id, platform_id, name, structure, currency, principal, entry_fee, investment_date, management_fee_bps, carry_bps, hurdle_bps, created_at) SELECT id, sub, id, 'V', 'single_company', 'USD', 1, 0, '2026-01-01', 0, 0, 0, now() FROM others",
      "INSERT INTO portfolio.venture_events (id, deal_id, kind, event_date, amount, created_at) SELECT id, id, 'fee', '2026-01-02', 1, now() FROM others",
      "INSERT INTO portfolio.fx_rates (from_ccy, to_ccy, rate_date, rate) SELECT 'X' || chr(65 + n % 26) || chr(65 + n / 26 % 26), 'USD', date '1990-01-01' + n / 676, 1 FROM others",
      "INSERT INTO budget.accounts (id, owner_id, name, kind, currency) SELECT id, sub, 'W', 'cash', 'USD' FROM others",
      "INSERT INTO budget.account_invitations (account_id, user_id) SELECT id, 'user' || n + 1 FROM others",
      "INSERT INTO budget.account_shares (account_id, user_id) SELECT id, 'user' || n + 1 FROM others",
      "INSERT INTO budget.categories (id, owner_id, name, kind) SELECT id, sub, 'C', 'expense' FROM others",
      "INSERT INTO budget.payees (id, owner_id, name) SELECT id, sub, 'P' FROM others",
      "INSERT INTO budget.tags (id, owner_id, name) SELECT id, sub, 'T' FROM others",
      "INSERT INTO budget.transactions (id, owner_id, account_id, kind, amount_minor, tx_date, title, category_id, needs_review, created_by) SELECT id, sub, id, 'expense', 1, '2026-01-02', 'Title', id, true, sub FROM others",
      "INSERT INTO budget.transaction_splits (transaction_id, position, category_id, amount_minor) SELECT id, 1, id, 1 FROM others",
      "INSERT INTO budget.budgets (id, owner_id, name, amount_minor, currency, recurrence, start_date) SELECT id, sub, 'B', 1, 'USD', 'monthly', '2026-01-01' FROM others",
      "INSERT INTO budget.recurring_transactions (id, owner_id, kind, title, account_id, tx_kind, amount_minor, frequency, start_date) SELECT id, sub, 'bill', 'S', id, 'expense', 1, 'monthly', '2026-01-01' FROM others",
      "INSERT INTO budget.rejected_recurring_transactions (id, owner_id, account_id, tx_kind, title, amount_minor, created_at) SELECT id, sub, id, 'expense', 'R', 1, now() FROM others",
      "INSERT INTO budget.objectives (id, owner_id, kind, name, target_minor, currency) SELECT id, sub, 'goal', 'O', 1, 'USD' FROM others",
      "INSERT INTO budget.rules (id, owner_id, name, position, conditions, actions) SELECT id, sub, 'R', 1, '[]', '[]' FROM others",
      "INSERT INTO budget.attachments (id, owner_id, transaction_id, file_name, media_type, size_bytes, created_at, stored_at) SELECT id, sub, id, 'a.pdf', 'application/pdf', 1, now(), now() FROM others",
      "INSERT INTO budget.bank_connections (id, owner_id, provider, name, encrypted_tokens, created_at, next_sync_at) SELECT id, sub, 'akahu', 'B', '\\x00', now(), now() + interval '1 day' FROM others",
      "INSERT INTO budget.connected_bank_accounts (id, bank_connection_id, provider_account_id, name, currency, account_id, since, load_from) SELECT id, id, 'A', 'A', 'USD', id, '2026-01-01', now() FROM others",
      "INSERT INTO budget.loaded_bank_transactions (connected_bank_account_id, provider_transaction_id) SELECT id, 'T' FROM others",
      "INSERT INTO portfolio.price_alerts (id, owner_id, asset_id, direction, price, created_at) SELECT id, sub, id, 'above', 1, now() FROM others",
      "INSERT INTO notification.notifications (id, user_id, kind, title, deduplication_key, in_app, created_at) SELECT id, sub, 'invitation', 'N', 'n', true, now() FROM others",
      "INSERT INTO notification.preferences (user_id, kind, in_app, email, web_push) SELECT sub, 'invitation', true, true, true FROM others",
      "INSERT INTO notification.email_addresses (user_id, email, verified_at, next_attempt_at, requested_at) SELECT sub, sub || '@example.com', now(), now(), now() FROM others",
      "INSERT INTO notification.push_subscriptions (id, user_id, endpoint, public_key, auth_secret, label, vapid_public_key, created_at) SELECT id, sub, 'https://fcm.googleapis.com/' || sub, repeat('B', 87), repeat('A', 22), 'L', repeat('B', 87), now() FROM others",
      "INSERT INTO notification.deliveries (notification_id, channel, next_attempt_at, delivered_at) SELECT id, 'email', now(), now() FROM others",
      "ANALYZE"
    ).foreach { statement =>
      val _ = Frag(statement.replace("$N", Others.toString), Nil, FragWriter.empty).update.run()
    }
  }

  // How many rows of each large table were read, also through an index that does not fit the question
  private def rowsRead(database: TestDatabase): UIO[Map[String, Long]] = database.transact {
    val _ = sql"SELECT pg_stat_clear_snapshot()::text".query[Option[String]].run()
    sql"""SELECT schemaname || '.' || relname, seq_tup_read + coalesce(idx_tup_fetch, 0) FROM pg_stat_user_tables
          WHERE schemaname IN ('portfolio', 'budget', 'notification') AND n_live_tup >= $Others"""
      .query[(String, Long)]
      .run()
      .toMap
  }

  def spec = suite("ManyUsersSpec")(
    test("no request of one user reads the rows of all others") {
      def field(body: String) =
        "\"id\":\"([^\"]+)\"".r
          .findFirstMatchIn(body)
          .flatMap(found => Option(found.group(1)))
          .getOrElse("")
      for {
        database <- TestDatabase.scoped()
        _        <- insertOthers(database)
        // Until the numbers of the inserts have arrived
        before <- rowsRead(database).repeatUntil(_.size >= 20).delay(100.millis)
        // The server reports what it read at the latest when its connections close
        statuses <- ZIO.scoped {
                      for {
                        server <- TestApiServer.start(Some(database))
                        call    = (method: String, path: String, body: String) =>
                                 server.call(method, path, Scopes, body, "anna")
                        account <- call(
                                     "POST",
                                     "/portfolio/accounts",
                                     """{"name":"A","kind":"brokerage","currency":"EUR"}"""
                                   ).map(r => field(r.body))
                        asset <- call(
                                   "POST",
                                   "/portfolio/assets",
                                   """{"symbol":"S1","name":"A","kind":"equity","currency":"USD"}"""
                                 ).map(r => field(r.body))
                        csv     = "date,type,symbol,quantity,price,currency\n2026-01-02,buy,S1,1,5,USD"
                        writes <- ZIO.foreach(
                                    List(
                                      ("POST", s"/portfolio/accounts/$account/import", csv),
                                      ("PUT", s"/portfolio/watchlist/$asset", ""),
                                      (
                                        "PUT",
                                        s"/portfolio/own-assets/$asset/quotes",
                                        """[{"date":"2026-01-02","close":1}]"""
                                      )
                                    )
                                  )(call.tupled)
                        // Without rates for the euro the reports in dollars are refused, after reading
                        answers <- ZIO.foreach(reads)(call("GET", _, ""))
                      } yield (writes.map(_.status), answers.map(_.status))
                    }
        after  <- rowsRead(database)
        tooMany = after.filter((table, rows) => rows - before.getOrElse(table, 0L) > Others / 2)
      } yield assertTrue(
        statuses._1.forall(_ < 300),
        statuses._2.forall(status => status == 200 || status == 400),
        statuses._2.count(_ == 200) >= reads.size - 3,
        tooMany.isEmpty
      )
    },
    test(
      "every foreign key between the tables of the users has an index, and every index is valid"
    ) {
      for {
        database <- TestDatabase.scoped()
        missing  <-
          database.transact(
            // The columns of the key are the first ones of some index, in any order
            sql"""SELECT c.conrelid::regclass || ' ' || c.conname FROM pg_constraint c
                  JOIN pg_namespace n ON n.oid = c.connamespace
                  WHERE c.contype = 'f' AND n.nspname IN ('portfolio', 'budget', 'notification') AND NOT EXISTS (
                    SELECT 1 FROM pg_index i WHERE i.indrelid = c.conrelid
                      AND (i.indkey::int2[])[0:cardinality(c.conkey) - 1] @> c.conkey)"""
              .query[String]
              .run()
              .toList
          )
        invalid <- database.transact(
                     sql"SELECT indexrelid::regclass::text FROM pg_index WHERE NOT indisvalid"
                       .query[String]
                       .run()
                       .toList
                   )
      } yield assertTrue(missing.isEmpty, invalid.isEmpty)
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(2.minutes) @@
    HeavySuite.oneAtATime

}
