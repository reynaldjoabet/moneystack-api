package moneystack.http

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.testkit.{TestApiServer, TestBankAccess, TestPushKeys}
import resourceserver.testkit.{TestDatabase, TestResourceServer}

/**
  * Extreme values in every field of a valid request: the answer may be a refusal, but never a 5xx,
  * and neither may the reads that follow when the value was accepted.
  */
object HostileInputSpec extends ZIOSpecDefault {

  private val Scopes =
    "portfolio:read portfolio:write budget:read budget:write accounting:read accounting:write market-data:write notifications:read notifications:write"

  /**
    * A path and the fields of a valid body for it, as JSON.
    */
  private final case class Valid(
      method: String,
      path: String,
      fields: List[(String, String)],
      inList: Boolean = false
  ) {

    def body(values: List[(String, String)]): String = {
      val document = values.map((name, value) => s"\"$name\":$value").mkString("{", ",", "}")
      if (inList) s"[$document]" else document
    }

  }

  private val Numbers = List(
    "0",
    "-1",
    "9223372036854775807",
    "-9223372036854775808",
    "2147483647",
    "9" * 40,
    s"0.${"0" * 40}1",
    "1e99",
    "1e-99"
  )

  private val Dates = List("0001-01-01", "9999-12-31", "+999999999-12-31", "-999999999-01-01")
    .map(date => s""""$date"""")

  private val Texts =
    List("\"\\u0000\"", "\"a\\u0000b\"", "\"\\ud800\"", s"\"${"x" * 9000}\"", "\"\"")

  private def isNumber(value: String) = value.headOption.exists(first => first.isDigit)

  private def isDate(value: String) = value.matches("\"\\d{4}-\\d\\d-\\d\\d\"")

  private def extremes(value: String): List[String] =
    "null" :: (if (isNumber(value)) Numbers else if (isDate(value)) Dates else Texts)

  private def attacks(valid: Valid): List[String] =
    for {
      (name, value) <- valid.fields
      extreme       <- extremes(value)
    } yield valid.body(
      valid.fields.map((other, old) => (other, if (other == name) extreme else old))
    )

  private val text = "\"Name\""
  private val usd  = "\"USD\""
  private val day  = "\"2026-01-01\""
  private val end  = "\"2026-12-31\""

  private def portfolio(account: String, asset: String, ventureDealId: String) = List(
    Valid(
      "POST",
      "/portfolio/shared-assets",
      List("symbol" -> "\"SHARED\"", "name" -> text, "kind" -> "\"etf\"", "currency" -> usd)
    ),
    Valid(
      "PUT",
      s"/portfolio/own-assets/$asset/price-source",
      List("provider" -> "\"yahoo\"", "symbol" -> "\"ABC\"")
    ),
    Valid(
      "POST",
      "/portfolio/price-alerts",
      List("assetId" -> s"\"$asset\"", "direction" -> "\"above\"", "price" -> "10")
    ),
    Valid(
      "PUT",
      s"/portfolio/own-assets/$asset/quotes",
      List("date" -> day, "close" -> "10"),
      inList = true
    ),
    Valid(
      "PUT",
      s"/portfolio/own-assets/$asset/classifications/region",
      List("category" -> text, "weightBps" -> "100"),
      inList = true
    ),
    Valid(
      "POST",
      "/portfolio/accounts",
      List("name" -> text, "kind" -> "\"brokerage\"", "currency" -> usd, "group" -> text)
    ),
    Valid(
      "POST",
      "/portfolio/assets",
      List("symbol" -> "\"ABC\"", "name" -> text, "kind" -> "\"equity\"", "currency" -> usd)
    ),
    Valid(
      "POST",
      "/portfolio/activities",
      List(
        "accountId" -> s"\"$account\"",
        "symbol"    -> "\"ABC\"",
        "kind"      -> "\"buy\"",
        "date"      -> day,
        "quantity"  -> "2",
        "unitPrice" -> "10",
        "fee"       -> "1",
        "currency"  -> usd,
        "note"      -> text
      )
    ),
    Valid(
      "POST",
      "/portfolio/activities",
      List(
        "accountId" -> s"\"$account\"",
        "kind"      -> "\"deposit\"",
        "date"      -> day,
        "amount"    -> "100",
        "currency"  -> usd
      )
    ),
    Valid(
      "POST",
      "/portfolio/limits",
      List(
        "name"        -> text,
        "year"        -> "2026",
        "limitAmount" -> "100",
        "currency"    -> usd,
        "accountIds"  -> s"[\"$account\"]",
        "startDate"   -> day,
        "endDate"     -> end
      )
    ),
    Valid(
      "POST",
      "/portfolio/goals",
      List(
        "name"                 -> text,
        "targetAmount"         -> "1000",
        "currency"             -> usd,
        "targetDate"           -> "\"2030-01-01\"",
        "monthlyContribution"  -> "10",
        "expectedAnnualReturn" -> "0.05",
        "funding"              -> "[]"
      )
    ),
    Valid(
      "POST",
      "/portfolio/alt-assets",
      List(
        "kind"             -> "\"real_estate\"",
        "name"             -> text,
        "currency"         -> usd,
        "purchasePrice"    -> "1000",
        "purchaseDate"     -> day,
        "ownershipBps"     -> "5000",
        "acquisitionCosts" -> "10",
        "notes"            -> text
      )
    ),
    Valid(
      "POST",
      "/portfolio/liabilities",
      List(
        "kind"                -> "\"personal\"",
        "name"                -> text,
        "currency"            -> usd,
        "principal"           -> "1200",
        "annualRate"          -> "0.12",
        "termMonths"          -> "12",
        "startDate"           -> day,
        "extraMonthlyPayment" -> "5"
      )
    ),
    Valid(
      "POST",
      "/portfolio/venture-platforms",
      List(
        "name"             -> text,
        "entryFeeBps"      -> "500",
        "managementFeeBps" -> "200",
        "carryBps"         -> "2000",
        "hurdleBps"        -> "800",
        "notes"            -> text
      )
    ),
    Valid(
      "POST",
      "/portfolio/ventures",
      List(
        "name"           -> text,
        "structure"      -> "\"single_company\"",
        "targetCompany"  -> text,
        "currency"       -> usd,
        "principal"      -> "1000",
        "entryFeeBps"    -> "500",
        "investmentDate" -> day,
        "expectedExit"   -> "\"2030-01-01\"",
        "carryBps"       -> "2000",
        "hurdleBps"      -> "800",
        "notes"          -> text
      )
    ),
    Valid(
      "POST",
      s"/portfolio/ventures/$ventureDealId/events",
      List(
        "kind"        -> "\"exit\"",
        "date"        -> day,
        "amount"      -> "1000",
        "valueAfter"  -> "5",
        "manualCarry" -> "10",
        "notes"       -> text
      )
    )
  )

  private def budget(budgetAccountId: String) = List(
    Valid(
      "POST",
      "/budget/accounts",
      List(
        "name"                -> text,
        "kind"                -> "\"checking\"",
        "currency"            -> usd,
        "openingBalanceMinor" -> "5"
      )
    ),
    Valid(
      "POST",
      "/budget/categories",
      List("name" -> text, "kind" -> "\"expense\"", "colour" -> "\"#ffffff\"")
    ),
    Valid("POST", "/budget/tags", List("name" -> text)),
    Valid("POST", "/budget/payees", List("name" -> text)),
    Valid(
      "POST",
      "/budget/transactions",
      List(
        "budgetAccountId" -> s"\"$budgetAccountId\"",
        "kind"            -> "\"expense\"",
        "amountMinor"     -> "100",
        "date"            -> day,
        "title"           -> text,
        "note"            -> text
      )
    ),
    Valid(
      "POST",
      "/budget/budgets",
      List(
        "name"         -> text,
        "amountMinor"  -> "100",
        "currency"     -> usd,
        "recurrence"   -> "\"monthly\"",
        "periodLength" -> "1",
        "startDate"    -> day,
        "endDate"      -> end,
        "rollover"     -> "true"
      )
    ),
    Valid(
      "POST",
      "/budget/recurring-transactions",
      List(
        "kind"             -> "\"subscription\"",
        "title"            -> text,
        "budgetAccountId"  -> s"\"$budgetAccountId\"",
        "txKind"           -> "\"expense\"",
        "amountMinor"      -> "100",
        "frequency"        -> "\"monthly\"",
        "interval"         -> "1",
        "startDate"        -> day,
        "endDate"          -> end,
        "maxOccurrences"   -> "5",
        "remindDaysBefore" -> "3"
      )
    ),
    Valid(
      "POST",
      "/budget/recurring-transactions/rejected",
      List(
        "budgetAccountId" -> s"\"$budgetAccountId\"",
        "txKind"          -> "\"expense\"",
        "title"           -> text,
        "amountMinor"     -> "100"
      )
    ),
    Valid(
      "POST",
      "/budget/objectives",
      List(
        "kind"         -> "\"goal\"",
        "name"         -> text,
        "targetMinor"  -> "100",
        "currency"     -> usd,
        "dueDate"      -> end,
        "counterparty" -> text
      )
    )
  )

  private val notifications = List(
    Valid(
      "PUT",
      "/notifications/preferences",
      List(
        "kind"    -> "\"price_alert\"",
        "inApp"   -> "true",
        "email"   -> "false",
        "webPush" -> "true"
      )
    ),
    Valid("PUT", "/notifications/email", List("email" -> "\"a@example.com\"")),
    Valid(
      "POST",
      "/notifications/push-subscriptions",
      List(
        "endpoint" -> "\"https://fcm.googleapis.com/a\"",
        "keys"     -> s"""{"p256dh":"${TestPushKeys.browserKey}","auth":"${TestPushKeys.authSecret}"}""",
        "label"    -> text
      )
    )
  )

  private def banks(bankConnection: String, bankAccount: String, budgetAccount: String) = List(
    Valid(
      "PUT",
      s"/budget/bank-connections/$bankConnection/accounts/$bankAccount",
      List("budgetAccountId" -> s"\"$budgetAccount\"", "since" -> day)
    ),
    Valid(
      "PUT",
      s"/budget/bank-connections/$bankConnection/tokens",
      List("token" -> "\"T\"")
    ),
    Valid(
      "POST",
      "/budget/bank-connections",
      List("provider" -> "\"akahu\"", "name" -> text, "token" -> "\"T\"", "appToken" -> "\"A\"")
    )
  )

  private def accounting(contact: String, account: String) = List(
    Valid(
      "POST",
      "/accountant/contacts",
      List(
        "kind"     -> "\"customer\"",
        "name"     -> text,
        "currency" -> usd,
        "email"    -> "\"a@example.com\""
      )
    ),
    Valid(
      "POST",
      "/accountant/ledger/accounts",
      List("code" -> "\"7777\"", "name" -> text, "accountType" -> "\"expense\"", "currency" -> usd)
    ),
    Valid(
      "POST",
      "/accountant/items",
      List(
        "sku"            -> "\"SKU-1\"",
        "name"           -> text,
        "kind"           -> "\"service\"",
        "sellPriceMinor" -> "100",
        "costPriceMinor" -> "50"
      )
    ),
    Valid(
      "POST",
      "/accountant/tax-rates",
      List("code" -> "\"VAT\"", "name" -> text, "rateBps" -> "2000")
    ),
    Valid(
      "POST",
      "/accountant/invoices",
      List(
        "contactId"    -> s"\"$contact\"",
        "date"         -> day,
        "dueDate"      -> end,
        "reference"    -> "\"R-1\"",
        "memo"         -> text,
        "exchangeRate" -> "1",
        "lines"        -> line(account, "2", "5000")
      )
    )
  )

  private def line(account: String, quantity: String, price: String) =
    s"""[{"description":"Work","quantity":$quantity,"unitPriceMinor":$price,"accountId":"$account"}]"""

  private def rates(path: String) = Valid(
    "PUT",
    path,
    List("from" -> "\"EUR\"", "to" -> usd, "date" -> day, "rate" -> "1.1"),
    inList = true
  )

  private val reads = List(
    "/portfolio/accounts",
    "/portfolio/assets",
    "/portfolio/activities",
    "/portfolio/holdings",
    "/portfolio/history?from=2025-12-01&to=2026-02-01",
    "/portfolio/performance?from=2025-12-01&to=2026-02-01",
    "/portfolio/income",
    "/portfolio/realized",
    "/portfolio/limits?year=2026",
    "/portfolio/goals",
    "/portfolio/liabilities",
    "/portfolio/liabilities/upcoming?days=366",
    "/portfolio/alt-assets",
    "/portfolio/net-worth",
    "/portfolio/net-worth/history",
    "/portfolio/venture-platforms",
    "/portfolio/price-alerts",
    "/notifications",
    "/notifications/preferences",
    "/notifications/email",
    "/notifications/push-subscriptions",
    "/portfolio/ventures",
    "/portfolio/ventures?asOf=2200-01-01",
    "/budget/accounts",
    "/budget/transactions",
    "/budget/export",
    "/budget/budgets",
    "/budget/recurring-transactions",
    "/budget/calendar",
    "/budget/calendar?loans=true",
    "/budget/recurring-transactions/suggestions",
    "/budget/recurring-transactions/rejected",
    "/budget/upcoming",
    "/budget/subscriptions/cost",
    "/budget/subscriptions/cost?loans=true",
    "/budget/objectives",
    "/budget/bank-connections",
    "/budget/insights/summary",
    "/budget/insights/categories",
    "/budget/insights/trend",
    "/budget/insights/cashflow",
    "/budget/insights/balances",
    "/budget/insights/balance-history",
    "/budget/insights/streak",
    "/budget/insights/recap",
    "/accountant/contacts",
    "/accountant/ledger/accounts",
    "/accountant/reports/trial-balance",
    "/accountant/reports/balance-sheet",
    "/accountant/reports/profit-and-loss",
    "/accountant/reports/ar-aging",
    "/accountant/reports/sales-tax",
    "/accountant/invoices",
    "/accountant/items"
  )

  private val queries = List(
    "/budget/transactions?q=%00",
    "/budget/transactions?limit=2147483647",
    "/budget/transactions?offset=-1",
    "/portfolio/net-worth?currency=%00",
    "/portfolio/liabilities/upcoming?days=-2147483648",
    "/portfolio/liabilities/upcoming?days=2147483647",
    "/budget/calendar?loans=maybe",
    "/budget/attachments?transaction=%00",
    "/budget/attachments",
    "/accountant/ledger/rates/%00",
    "/portfolio/targets/%00/drift",
    "/accountant/contacts?kind=%00"
  )

  private def id(body: String): String =
    "\"id\":\"([^\"]+)\"".r
      .findFirstMatchIn(body)
      .flatMap(found => Option(found.group(1)))
      .getOrElse("")

  /**
    * What was sent and the status, for each answer that is a server error.
    */
  private def failures(server: TestResourceServer, requests: List[(String, String, String)]) =
    ZIO
      .foreach(requests) { (method, path, body) =>
        server
          .call(method, path, Scopes, body)
          .map(reply => (reply.status, s"$method $path ${body.take(400)}"))
      }
      .map(_.filter((status, _) => status >= 500))

  /**
    * Each feature has a server and a database of its own, and is read after everything was sent.
    */
  private def refusedOrStored(
      name: String,
      valid: (TestResourceServer, TestDatabase) => Task[List[Valid]]
  ) = test(name) {
    for {
      database <- TestDatabase.scoped()
      _        <- database.transact(
             sql"INSERT INTO accounting.accountant (subject) VALUES ('user-1')".update.run()
           )
      server <- TestApiServer.start(Some(database), bankTokenCipher = Some(TestBankAccess.cipher))
      bodies <- valid(server, database)
      honest <-
        ZIO.foreach(bodies)(one => server.call(one.method, one.path, Scopes, one.body(one.fields)))
      errors <- failures(
                  server,
                  bodies.flatMap(one => attacks(one).map(body => (one.method, one.path, body)))
                )
      broken <- failures(server, (reads ++ queries).map(path => ("GET", path, "")))
      answers = honest
                  .map(reply => if (reply.status < 300) "" else s"${reply.status} ${reply.body}")
                  .filter(_.nonEmpty)
    } yield assertTrue(answers.isEmpty, errors.isEmpty, broken.isEmpty)
  }

  def spec = suite("HostileInputSpec")(
    refusedOrStored(
      "portfolio",
      (server, _) =>
        for {
          account <- server.call(
                       "POST",
                       "/portfolio/accounts",
                       Scopes,
                       """{"name":"A","kind":"brokerage","currency":"USD"}"""
                     )
          asset <- server.call(
                     "POST",
                     "/portfolio/assets",
                     Scopes,
                     """{"symbol":"OWN","name":"Own","kind":"equity","currency":"USD"}"""
                   )
          venture <-
            server.call(
              "POST",
              "/portfolio/ventures",
              Scopes,
              """{"name":"V","structure":"single_company","currency":"USD","principal":10,"investmentDate":"1900-01-01"}"""
            )
        } yield rates("/portfolio/fx-rates") ::
          portfolio(id(account.body), id(asset.body), id(venture.body))
    ),
    refusedOrStored(
      "budget",
      (server, _) =>
        server
          .call(
            "POST",
            "/budget/accounts",
            Scopes,
            """{"name":"A","kind":"checking","currency":"USD"}"""
          )
          .map(reply => rates("/budget/fx-rates") :: budget(id(reply.body)))
    ),
    refusedOrStored(
      "accounting",
      (server, database) =>
        for {
          contact <- server.call(
                       "POST",
                       "/accountant/contacts",
                       Scopes,
                       """{"kind":"customer","name":"Acme","currency":"USD"}"""
                     )
          account <- database.transact(
                       sql"SELECT id::text FROM accounting.ledger_accounts WHERE code = '4200'"
                         .query[String]
                         .run()
                         .head
                     )
        } yield accounting(id(contact.body), account)
    ),
    refusedOrStored("notifications", (_, _) => ZIO.succeed(notifications)),
    refusedOrStored(
      "banks",
      (server, database) =>
        for {
          connected <- server.call(
                         "POST",
                         "/budget/bank-connections",
                         Scopes,
                         """{"provider":"simplefin","token":"T"}"""
                       )
          budgetAccount <- server.call(
                             "POST",
                             "/budget/accounts",
                             Scopes,
                             """{"name":"A","kind":"checking","currency":"USD"}"""
                           )
          _           <- TestBankAccess.make.flatMap(_.setup(database))
          bankAccount <-
            database.transact(
              sql"SELECT id::text FROM budget.connected_bank_accounts WHERE currency = 'USD'"
                .query[String]
                .run()
                .head
            )
        } yield banks(id(connected.body), bankAccount, id(budgetAccount.body))
    ),
    test("CSV files") {
      val columns = "date,type,symbol,quantity,unit_price,amount,currency,title,note"
      val rows    = List(
        "+999999999-12-31,deposit,,,,5,USD,T,",
        "2026-01-01,deposit,,,,99999999999999999999999999999999,USD,T,",
        "2026-01-01,deposit,,,,0.0000000000000000001,USD,T,",
        "2026-01-01,buy,ABC,99999999999999999999999,99999999999999999999999,,USD,T,",
        "2026-01-01,deposit,,,,5,USD,a\u0000b,\u0000",
        "2026-01-01,income,,,,0.001,USD,T,",
        "2026-01-01,income,,,,9223372036854775807,USD,T,"
      )
      for {
        server  <- TestApiServer.start()
        account <- server.call(
                     "POST",
                     "/portfolio/accounts",
                     Scopes,
                     """{"name":"A","kind":"brokerage","currency":"USD"}"""
                   )
        createdBudgetAccount <- server.call(
                                  "POST",
                                  "/budget/accounts",
                                  Scopes,
                                  """{"name":"A","kind":"checking","currency":"USD"}"""
                                )
        paths = List(
                  s"/portfolio/accounts/${id(account.body)}/import",
                  s"/budget/accounts/${id(createdBudgetAccount.body)}/import"
                )
        good    = List("2026-01-01,deposit,,,,5,USD,T,", "2026-01-01,income,,,,5,USD,T,")
        honest <- ZIO.foreach(paths.zip(good))((path, row) =>
                    server.call("POST", path, Scopes, s"$columns\n$row")
                  )
        errors <- failures(
                    server,
                    for {
                      path <- paths
                      row  <- rows
                    } yield ("POST", path, s"$columns\n$row")
                  )
        broken <- failures(server, reads.filterNot(_.contains("accountant")).map(("GET", _, "")))
      } yield assertTrue(
        honest.map(_.status) == List(200, 200),
        honest.forall(_.body.contains("\"imported\":1")),
        errors.isEmpty,
        broken.isEmpty
      )
    }
  ) @@ TestAspect.withLiveClock

}
