package bench

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.{HexFormat, UUID}

import zio.*

import com.augustnagro.magnum.*
import resourceserver.testkit.TestDatabase

/**
  * A database as it is after some years: one user who has nearly as much as one may store, many
  * others with less, the prices of the assets, and all exchange rates since 1999. The same every
  * time, ids included, so that the answers of two runs can be compared.
  */
object BenchData {

  /**
    * The user that the requests are for.
    */
  val User = "anna"

  val From = "2022-01-01"
  val To   = "2026-12-28"

  /**
    * One of each that belongs to the user.
    */
  val BudgetAccount: UUID     = sameId("account", "1-1")
  val InvestmentAccount: UUID = sameId("investment", "1")

  // As `id` below, which is for SQL
  private[bench] def sameId(kind: String, number: String): UUID = {
    val hex = HexFormat
      .of()
      .formatHex(MessageDigest.getInstance("MD5").digest(s"$kind$number".getBytes(UTF_8)))
    UUID.fromString(hex.replaceFirst("(.{8})(.{4})(.{4})(.{4})(.{12})", "$1-$2-$3-$4-$5"))
  }

  // A UUID that is the same in every run
  private def id(kind: String, number: String) = s"md5('$kind' || $number)::uuid"

  private val statements = List(
    // Rates: those of the European Central Bank since 1999, on working days, for 30 currencies
    """CREATE TEMP TABLE rates AS
       SELECT 'EUR' AS from_ccy, ccy AS to_ccy, day::date AS rate_date, round((1 + ordinality * 0.1 + 0.05 * sin(extract(epoch FROM day) / 1e7))::numeric, 4) AS rate
       FROM unnest(ARRAY['USD','GBP','CHF','JPY','CAD','AUD','SEK','NOK','DKK','PLN','CZK','HUF','RON','BGN','TRY',
                         'ILS','INR','CNY','HKD','SGD','KRW','THB','MYR','IDR','PHP','MXN','BRL','ZAR','NZD','ISK']) WITH ORDINALITY AS c(ccy, ordinality),
            generate_series(date '1999-01-04', date '2026-12-28', interval '1 day') AS day
       WHERE extract(isodow FROM day) < 6""",
    "INSERT INTO budget.fx_rates SELECT * FROM rates",
    "INSERT INTO portfolio.fx_rates SELECT * FROM rates",
    // Users: number 1 is the one measured
    s"CREATE TEMP TABLE people AS SELECT n, CASE n WHEN 1 THEN '$User' ELSE 'user' || n END AS sub FROM generate_series(1, 501) n",
    // Budget
    s"""INSERT INTO budget.accounts (id, owner_id, name, kind, currency, created_at)
       SELECT ${id("account", "n || '-' || k")}, sub, 'Account ' || k, 'checking',
              CASE WHEN n > 1 THEN 'USD' WHEN k = 7 THEN 'EUR' WHEN k = 8 THEN 'GBP' ELSE 'USD' END, '2022-01-01'
       FROM people, generate_series(1, 8) k WHERE n = 1 OR k <= 2""",
    s"""INSERT INTO budget.categories (id, owner_id, name, kind, parent_id)
       SELECT ${id(
        "category",
        "n || '-' || k"
      )}, sub, 'Category ' || k, CASE WHEN k > 27 THEN 'income' ELSE 'expense' END, NULL
       FROM people, generate_series(1, 30) k""",
    s"UPDATE budget.categories c SET parent_id = ${id("category", "'1-' || k % 9 + 1")} FROM generate_series(10, 27) k WHERE c.id = ${id("category", "'1-' || k")}",
    s"INSERT INTO budget.payees (id, owner_id, name) SELECT ${id("payee", "n || '-' || k")}, sub, 'Payee ' || k FROM people, generate_series(1, 200) k WHERE n = 1 OR k <= 10",
    s"INSERT INTO budget.tags (id, owner_id, name) SELECT ${id("tag", "n || '-' || k")}, sub, 'Tag ' || k FROM people, generate_series(1, 20) k WHERE n = 1 OR k <= 2",
    s"""INSERT INTO budget.transactions (id, owner_id, account_id, kind, amount_minor, tx_date, title, category_id, category_source, payee_id, tags, needs_review, import_key, created_by, created_at)
       SELECT ${id("transaction", "n || '-' || k")}, sub,
              ${id("account", "n || '-' || CASE WHEN n = 1 THEN k % 8 + 1 ELSE k % 2 + 1 END")},
              CASE WHEN k % 30 >= 27 THEN 'income' ELSE 'expense' END, 100 + k * 7919 % 20000, date '$From' + (k * 1823 / count),
              'Shop ' || k * 31 % 300, ${id("category", "n || '-' || k % 30 + 1")}, 'manual',
              ${id(
        "payee",
        "n || '-' || CASE WHEN n = 1 THEN k * 31 % 200 + 1 ELSE k % 10 + 1 END"
      )},
              CASE WHEN n = 1 AND k % 5 = 0 THEN ARRAY[${id(
        "tag",
        "'1-' || k % 20 + 1"
      )}] ELSE '{}' END,
              k % 100 = 0, 'key' || k, sub, date '$From' + (k * 1823 / count)
       FROM (SELECT *, CASE n WHEN 1 THEN 15000 ELSE 500 END AS count FROM people) p, generate_series(1, count) k""",
    s"""INSERT INTO budget.transaction_splits (transaction_id, position, category_id, amount_minor)
       SELECT ${id("transaction", "'1-' || k")}, part, ${id(
        "category",
        "'1-' || (k + part) % 27 + 1"
      )},
              CASE part WHEN 1 THEN 50 ELSE 50 + k * 7919 % 20000 END
       FROM generate_series(20, 15000, 30) k, generate_series(1, 2) part""",
    s"""INSERT INTO budget.budgets (id, owner_id, name, amount_minor, currency, recurrence, start_date, category_ids, created_at)
       SELECT ${id(
        "budget",
        "k"
      )}, '$User', 'Budget ' || k, 100000, CASE k WHEN 10 THEN 'EUR' ELSE 'USD' END, 'monthly', '$From',
              ARRAY[${id("category", "'1-' || k")}], '$From' FROM generate_series(1, 10) k""",
    s"""INSERT INTO budget.recurring_transactions (id, owner_id, kind, title, account_id, tx_kind, amount_minor, frequency, start_date, next_index, created_at)
       SELECT ${id("recurring", "k")}, '$User', 'subscription', 'Subscription ' || k, ${id(
        "account",
        "'1-' || k % 8 + 1"
      )}, 'expense', 999, 'monthly',
              date '2026-01-01' + k, 12, '2026-01-01' FROM generate_series(1, 20) k""",
    s"INSERT INTO budget.objectives (id, owner_id, kind, name, target_minor, currency, created_at) SELECT ${id("objective", "k")}, '$User', 'goal', 'Goal ' || k, 1000000, 'USD', '$From' FROM generate_series(1, 5) k",
    s"UPDATE budget.transactions t SET objective_id = ${id("objective", "k % 5 + 1")} FROM generate_series(1, 15000, 100) k WHERE t.id = ${id("transaction", "'1-' || k")}",
    // Portfolio: 40 of 200 shared assets, with a price for each working day of 10 years
    s"""INSERT INTO portfolio.assets (id, symbol, name, kind, currency, created_at)
       SELECT ${id(
        "asset",
        "k"
      )}, 'SYM' || k, 'Company ' || k, 'equity', CASE k % 5 WHEN 0 THEN 'EUR' WHEN 1 THEN 'GBP' ELSE 'USD' END, '$From' FROM generate_series(1, 200) k""",
    s"""INSERT INTO portfolio.quotes (asset_id, quote_date, close)
       SELECT ${id(
        "asset",
        "k"
      )}, day::date, round((50 + k + 20 * sin(extract(epoch FROM day) / 1e7 + k))::numeric, 2)
       FROM generate_series(1, 200) k, generate_series(date '2017-01-02', date '$To', interval '1 day') AS day
       WHERE extract(isodow FROM day) < 6""",
    s"INSERT INTO portfolio.classifications (asset_id, taxonomy, category, weight_bps) SELECT ${id("asset", "k")}, 'region', 'Region ' || k % 6, 10000 FROM generate_series(1, 200) k",
    s"INSERT INTO portfolio.accounts (id, owner_id, name, kind, tracking, currency, created_at) SELECT ${id("investment", "k")}, '$User', 'Broker ' || k, 'brokerage', 'activities', 'USD', '$From' FROM generate_series(1, 3) k",
    s"""INSERT INTO portfolio.activities (id, account_id, asset_id, kind, activity_date, quantity, unit_price, amount, currency, created_at)
       SELECT ${id("activity", "k")}, ${id("investment", "k % 3 + 1")}, CASE WHEN k > 3 THEN ${id(
        "asset",
        "k % 40 + 1"
      )} END,
              CASE WHEN k <= 3 THEN 'deposit' WHEN k % 7 = 0 THEN 'dividend' ELSE 'buy' END,
              date '$From' + (CASE WHEN k <= 3 THEN 0 ELSE k * 1800 / 2500 END),
              CASE WHEN k > 3 AND k % 7 > 0 THEN 1 + k % 5 END, CASE WHEN k > 3 AND k % 7 > 0 THEN 60 + k % 40 END,
              CASE WHEN k <= 3 THEN 1000000 WHEN k % 7 = 0 THEN 25 END,
              CASE WHEN k <= 3 THEN 'USD' ELSE (CASE (k % 40 + 1) % 5 WHEN 0 THEN 'EUR' WHEN 1 THEN 'GBP' ELSE 'USD' END) END, '$From'
       FROM generate_series(1, 2500) k""",
    s"INSERT INTO portfolio.watchlist (owner_id, asset_id, added_at) SELECT '$User', ${id("asset", "k")}, '$From' FROM generate_series(1, 30) k",
    s"INSERT INTO portfolio.alt_assets (id, owner_id, kind, name, currency, purchase_price, purchase_date) SELECT ${id("alt", "k")}, '$User', 'other', 'House ' || k, CASE k WHEN 1 THEN 'EUR' ELSE 'USD' END, 100000, '$From' FROM generate_series(1, 3) k",
    s"INSERT INTO portfolio.liabilities (id, owner_id, kind, name, currency, principal, annual_rate, term_months, start_date) SELECT ${id("loan", "k")}, '$User', 'personal', 'Loan ' || k, 'USD', 100000, 0.03, 360, '$From' FROM generate_series(1, 2) k",
    s"INSERT INTO notification.notifications (id, user_id, kind, title, deduplication_key, in_app, created_at) SELECT ${id("notification", "k")}, '$User', 'invitation', 'N ' || k, 'n' || k, true, '2026-12-01' FROM generate_series(1, 200) k"
  )

  /**
    * All in one transaction, because a temporary table lives as long as its connection.
    */
  def insert(testDatabase: TestDatabase): UIO[Unit] = testDatabase.transact {
    (statements :+ "ANALYZE").foreach { statement =>
      val _ = Frag(statement, Nil, FragWriter.empty).update.run()
    }
  }

}
