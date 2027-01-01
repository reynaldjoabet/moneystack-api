package moneystack.http

import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.http.routes.FeatureRoutes
import moneystack.testkit.TestApiServer
import resourceserver.model.{ClientId, NonNegativeDuration}
import resourceserver.testkit.{TestDatabase, TestHttpClient, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply

/**
  * Portfolio, budget and accounting through the whole server: tokens, proofs, scopes and a
  * PostgreSQL on which the server only has the rights that the deployment gives it.
  */
object FeatureRoutesSpec extends ZIOSpecDefault {

  private val PortfolioAll  = "portfolio:read portfolio:write"
  private val BudgetAll     = "budget:read budget:write"
  private val AccountingAll = "accounting:read accounting:write"
  private val Everything    = s"$PortfolioAll $BudgetAll $AccountingAll market-data:write"

  private val newBudgetAccount = """{"name":"Main","kind":"checking","currency":"USD"}"""
  private val customer         = """{"kind":"customer","name":"Acme","currency":"USD"}"""

  private val loan =
    """{"kind":"personal","name":"Loan","currency":"USD","principal":1200,"annualRate":0.12,"termMonths":12,"startDate":"2026-01-01","repayment":"fixed_principal"}"""

  private val budgetRate = """[{"from":"EUR","to":"USD","date":"2026-01-01","rate":1.1}]"""

  private def field(reply: Reply, name: String): String =
    s""""$name":"([^"]+)"""".r
      .findFirstMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))
      .getOrElse("")

  private def isAccountant(database: TestDatabase, user: String): UIO[Unit] =
    database
      .transact(sql"INSERT INTO accounting.accountant (subject) VALUES ($user)".update.run())
      .unit

  private val withBooks: RIO[Scope, (TestDatabase, TestResourceServer)] =
    for {
      database <- TestDatabase.scoped()
      _        <- isAccountant(database, "accountant-1")
      server   <- TestApiServer.start(database = Some(database))
    } yield (database, server)

  private val access = suite("access")(
    test("refused without a token, in every feature") {
      for {
        server  <- TestApiServer.start()
        replies <- ZIO.foreach(
                     List("/portfolio/accounts", "/budget/accounts", "/accountant/ledger/accounts")
                   )(TestHttpClient.send(server.port, _))
      } yield assertTrue(replies.map(_.status) == List(401, 401, 401))
    },
    test("each feature needs its own scope, and reading does not allow changing") {
      val readers = List(
        ("/portfolio/accounts", "portfolio:read"),
        ("/budget/accounts", "budget:read"),
        ("/accountant/ledger/accounts", "accounting:read")
      )
      val changes = List(
        ("POST", "/portfolio/liabilities", loan, "portfolio:write"),
        ("POST", "/budget/accounts", newBudgetAccount, "budget:write"),
        ("POST", "/accountant/contacts", customer, "accounting:write")
      )
      for {
        (_, server) <- withBooks
        allowed     <- ZIO.foreach(readers)((path, scope) =>
                     server.call("GET", path, scope, user = "accountant-1")
                   )
        others <- ZIO.foreach(readers)((path, scope) =>
                    server.call(
                      "GET",
                      path,
                      Everything.replace(scope, "").trim.replace("  ", " "),
                      user = "accountant-1"
                    )
                  )
        written <- ZIO.foreach(changes)((method, path, body, scope) =>
                     server.call(method, path, scope, body, "accountant-1")
                   )
        onlyRead <- ZIO.foreach(changes)((method, path, body, scope) =>
                      server.call(
                        method,
                        path,
                        Everything.replace(scope, "").trim.replace("  ", " "),
                        body,
                        "accountant-1"
                      )
                    )
      } yield assertTrue(
        allowed.map(_.status) == List(200, 200, 200),
        others.map(_.status) == List(403, 403, 403),
        others.forall(_.body.contains("insufficient_scope")),
        written.map(_.status) == List(201, 201, 201),
        onlyRead.map(_.status) == List(403, 403, 403),
        onlyRead.forall(_.body.contains("insufficient_scope"))
      )
    },
    test(
      "bank, accounting, notification-target and shared market writes recheck revocation after a cached read"
    ) {
      def check(method: String, path: String, body: String) = for {
        database <- TestDatabase.scoped()
        _        <- isAccountant(database, "user-1")
        server   <- TestApiServer.start(
                    database = Some(database),
                    cacheTtl = NonNegativeDuration(10, SECONDS)
                  )
        token <-
          server.newToken(
            _ + ("scope" -> "\"budget:read budget:write accounting:read accounting:write notifications:read notifications:write market-data:write\"")
          )
        send = (verb: String, target: String, nonce: Option[String], payload: String) =>
                 server
                   .newProof(
                     token,
                     nonce,
                     _ ++ Map(
                       "htm" -> s"\"$verb\"",
                       "htu" -> s"\"https://api.example/v1$target\""
                     )
                   )
                   .flatMap(proof =>
                     TestHttpClient.send(
                       server.port,
                       target,
                       List("Authorization" -> s"DPoP $token", "DPoP" -> proof),
                       verb,
                       payload
                     )
                   )
        challenge <- send("GET", "/budget/accounts", None, "")
        nonce      = challenge.headers.get("dpop-nonce")
        read      <- send("GET", "/budget/accounts", nonce, "")
        _         <- ZIO.succeed(server.authorizationServer.revoke(token))
        cached    <- send("GET", "/budget/accounts", nonce, "")
        denied    <- send(method, path, nonce, body)
      } yield assertTrue(
        read.status == 200,
        cached.status == 200,
        denied.status == 401,
        denied.body.contains("invalid_token")
      )
      ZIO
        .foreach(
          List(
            ("POST", "/budget/bank-connections", ""),
            ("PUT", "/budget/fx-rates", budgetRate),
            ("POST", "/accountant/contacts", customer),
            ("PUT", "/notifications/email", """{"email":"a@example.com"}""")
          )
        )(check(_, _, _))
        .map(_.reduce(_ && _))
    },
    test("a stalled revocation check fails closed while liveness remains available") {
      for {
        server  <- TestApiServer.start()
        auth     = server.authorizationServer
        _       <- ZIO.succeed(auth.setHanging(true))
        request <- server.call("PUT", "/budget/fx-rates", "market-data:write", budgetRate).fork
        // The test issuer stalls before counting the call. Check that the write is still pending
        // when the health response arrives.
        _       <- ZIO.sleep(150.millis)
        live    <- TestHttpClient.send(server.port, "/health/live")
        pending <- request.poll
        denied  <- request.join.ensuring(ZIO.succeed(auth.setHanging(false)))
      } yield assertTrue(live.status == 200, pending.isEmpty, denied.status == 503)
    },
    test("assets, prices and rates of all users need a scope of their own") {
      val userScopes = s"$PortfolioAll $BudgetAll"
      val asset      = """{"symbol":"ABC","name":"A","kind":"equity","currency":"USD"}"""
      for {
        server  <- TestApiServer.start()
        refused <-
          ZIO.foreach(
            List(
              ("POST", "/portfolio/shared-assets", asset),
              ("PUT", "/budget/fx-rates", budgetRate),
              ("PUT", "/portfolio/fx-rates", budgetRate),
              ("PUT", "/portfolio/quotes", "[]"),
              (
                "PUT",
                "/portfolio/assets/00000000-0000-0000-0000-000000000001/classifications/region",
                "[]"
              )
            )
          )((method, path, body) => server.call(method, path, userScopes, body))
        saved  <- server.call("PUT", "/budget/fx-rates", "market-data:write", budgetRate)
        saved2 <- server.call("PUT", "/portfolio/fx-rates", "market-data:write", budgetRate)
      } yield assertTrue(
        refused.map(_.status) == List(403, 403, 403, 403, 403),
        refused.forall(_.body.contains("insufficient_scope")),
        (saved.status, saved.body) == (200, """{"saved":1}"""),
        (saved2.status, saved2.body) == (200, """{"saved":1}""")
      )
    },
    test(
      "market-data client allowlist blocks non-allowlisted clients even with market-data:write"
    ) {
      def callAs(server: TestResourceServer, clientId: String) = for {
        token <- server.newToken(
                   _ ++ Map(
                     "scope"     -> "\"market-data:write\"",
                     "client_id" -> s"\"$clientId\""
                   )
                 )
        send = (nonce: Option[String]) =>
                 server
                   .newProof(
                     token,
                     nonce,
                     _ ++ Map(
                       "htm" -> "\"PUT\"",
                       "htu" -> "\"https://api.example/v1/budget/fx-rates\""
                     )
                   )
                   .flatMap(proof =>
                     TestHttpClient.send(
                       server.port,
                       "/budget/fx-rates",
                       List("Authorization" -> s"DPoP $token", "DPoP" -> proof),
                       "PUT",
                       budgetRate
                     )
                   )
        challenge <- send(None)
        reply     <- send(challenge.headers.get("dpop-nonce"))
      } yield reply
      for {
        server  <- TestApiServer.start(marketDataClientIds = Some(Set(ClientId("market-loader"))))
        denied  <- callAs(server, "user-web-app")
        allowed <- callAs(server, "market-loader")
      } yield assertTrue(
        denied.status == 403,
        allowed.status == 200,
        allowed.body == """{"saved":1}"""
      )
    },
    test("the books are for accountants only, whatever the scope says, until they are removed") {
      def removed(database: TestDatabase) = database.transact(
        sql"DELETE FROM accounting.accountant WHERE subject = 'accountant-1'".update.run()
      )
      val paths = List(
        "/accountant/ledger/accounts",
        "/accountant/contacts",
        "/accountant/banking/rules",
        "/accountant/recurring"
      )
      for {
        (database, server) <- withBooks
        stranger           <- ZIO.foreach(paths)(server.call("GET", _, AccountingAll, user = "user-1"))
        write              <- server.call("POST", "/accountant/contacts", AccountingAll, customer, "user-1")
        accountant         <-
          ZIO.foreach(paths)(server.call("GET", _, AccountingAll, user = "accountant-1"))
        _     <- removed(database)
        after <- server.call("GET", paths.head, AccountingAll, user = "accountant-1")
        count <- database.transact(
                   sql"SELECT count(*) FROM accounting.contacts".query[Long].run().head
                 )
      } yield assertTrue(
        stranger.map(_.status).distinct == List(403),
        stranger.forall(_.body.contains("not an accountant")),
        write.status == 403,
        accountant.map(_.status).distinct == List(200),
        after.status == 403,
        count == 0L
      )
    },
    test("another user's rows are not found, and stay as they are") {
      for {
        server <- TestApiServer.start()
        mine   <- server.call("POST", "/budget/accounts", BudgetAll, newBudgetAccount, "anna")
        id      = field(mine, "id")
        theirs <- server.call("GET", "/budget/accounts", BudgetAll, user = "ben")
        close  <- server.call(
                   "POST",
                   s"/budget/accounts/$id/archive",
                   BudgetAll,
                   """{"archived":true}""",
                   "ben"
                 )
        steal <- server.call(
                   "POST",
                   s"/budget/accounts/$id/shares",
                   BudgetAll,
                   """{"userId":"ben"}""",
                   "ben"
                 )
        debt <- server.call("POST", "/portfolio/liabilities", PortfolioAll, loan, "anna")
        pay  <- server.call(
                 "POST",
                 s"/portfolio/liabilities/${field(debt, "id")}/payments",
                 PortfolioAll,
                 """{"date":"2026-02-01","amount":112}""",
                 "ben"
               )
        after <- server.call("GET", "/budget/accounts", BudgetAll, user = "anna")
      } yield assertTrue(
        mine.status == 201,
        id.nonEmpty,
        (theirs.status, theirs.body) == (200, "[]"),
        close.status == 404,
        steal.status == 404,
        debt.status == 201,
        pay.status == 404,
        after.body.contains(""""archived":false""")
      )
    },
    test("an owner in the body or the address is ignored: the owner is the user of the token") {
      for {
        database <- TestDatabase.scoped()
        server   <- TestApiServer.start(database = Some(database))
        _        <- server.call(
               "POST",
               "/budget/accounts?ownerId=anna&owner_id=anna",
               BudgetAll,
               """{"name":"Main","kind":"checking","currency":"USD","ownerId":"anna","owner_id":"anna"}""",
               "ben"
             )
        owners <- database.transact(
                    sql"SELECT owner_id FROM budget.accounts".query[String].run().toList
                  )
      } yield assertTrue(owners == List("ben"))
    }
  )

  private val answers = suite("answers")(
    test("a portfolio: a watchlist, a loan and its payments, and the net worth") {
      val asset = """{"symbol":"WATCHR","name":"Watched","kind":"equity","currency":"USD"}"""
      for {
        server <- TestApiServer.start()
        call    = server.call(_, _, PortfolioAll, _)
        made   <- call("POST", "/portfolio/assets", asset)
        twice  <- call("POST", "/portfolio/assets", asset)
        put    <- call("PUT", s"/portfolio/watchlist/${field(made, "id")}", "")
        seen   <- call("GET", "/portfolio/watchlist", "")
        del    <- call("DELETE", s"/portfolio/watchlist/${field(made, "id")}", "")
        debt   <- call("POST", "/portfolio/liabilities", loan)
        path    = s"/portfolio/liabilities/${field(debt, "id")}/payments"
        paid   <- call("POST", path, """{"date":"2026-02-01","amount":112}""")
        much   <- call("POST", path, """{"date":"2026-02-01","amount":99999}""")
        list   <- call("GET", path, "")
        worth  <- call("GET", "/portfolio/net-worth?exclude=vehicle&exclude=real_estate", "")
        bad    <- call("GET", "/portfolio/net-worth?exclude=boat", "")
      } yield assertTrue(
        (made.status, twice.status) == (201, 409),
        (put.status, del.status) == (204, 204),
        seen.body.contains("WATCHR"),
        paid.status == 201,
        much.status == 400,
        list.body.contains(field(paid, "id")),
        worth.status == 200,
        bad.status == 400,
        bad.headers.get("content-type").exists(_.startsWith("application/json"))
      )
    },
    test("the payments of loans, in the portfolio, and in the budget for who may read both") {
      val both = "budget:read portfolio:read"
      for {
        server <- TestApiServer.start()
        today  <- Clock.instant.map(_.toString.take(10))
        // Its first payment is due in a month
        made <- server.call(
                  "POST",
                  "/portfolio/liabilities",
                  PortfolioAll,
                  loan.replace("2026-01-01", today)
                )
        id        = field(made, "id")
        to        = java.time.LocalDate.parse(today).plusMonths(1).toString
        calendar  = s"/budget/calendar?from=$today&to=$to"
        cost      = "/budget/subscriptions/cost"
        upcoming <- server.call("GET", "/portfolio/liabilities/upcoming?days=31", "portfolio:read")
        none     <- server.call("GET", "/portfolio/liabilities/upcoming?days=5", "portfolio:read")
        others   <-
          server.call("GET", "/portfolio/liabilities/upcoming", "portfolio:read", user = "user-2")
        with1    <- server.call("GET", s"$calendar&loans=true", both)
        with2    <- server.call("GET", s"$cost?loans=true", both)
        theirs   <- server.call("GET", s"$calendar&loans=true", both, user = "user-2")
        without1 <- server.call("GET", calendar, "budget:read")
        without2 <- server.call("GET", cost, "budget:read")
        refused1 <- server.call("GET", s"$calendar&loans=true", "budget:read")
        refused2 <- server.call("GET", s"$cost?loans=true", "budget:read")
        // Reading a loan with a scope that only allows changing it, or for another feature
        refused3 <-
          server.call("GET", s"$calendar&loans=true", "budget:read portfolio:write accounting:read")
      } yield assertTrue(
        made.status == 201,
        upcoming.status == 200,
        upcoming.body.contains(id),
        upcoming.body.contains(s""""due":"$to""""),
        none.body == "[]",
        others.body == "[]",
        // 100.00 of principal and 12.00 of interest
        with1.body.contains(id),
        with1.body.contains(""""expectedExpenseMinor":11200"""),
        with2.body.contains(""""loansMonthlyMinor":11200"""),
        theirs.status == 200,
        !theirs.body.contains(id),
        (without1.status, without2.status) == (200, 200),
        !without1.body.contains(id),
        without1.body.contains(""""expectedExpenseMinor":0"""),
        !without2.body.contains("loansMonthlyMinor"),
        List(refused1, refused2, refused3).map(_.status) == List(403, 403, 403),
        refused1.body.contains("insufficient_scope"),
        !refused1.body.contains(id)
      )
    },
    test("a budget: review, transfers, calendar, filters and the CSV export") {
      val unknown = "00000000-0000-0000-0000-000000000001"
      for {
        server <- TestApiServer.start()
        get     = server.call("GET", _, BudgetAll)
        review <- get("/budget/review?limit=5")
        found  <- get("/budget/transfers/suggestions?from=2026-01-01&to=2026-12-31")
        cal    <- get("/budget/calendar?from=2026-03-01&to=2026-03-31&currency=USD")
        listed <- get("/budget/transactions?minAmountMinor=5&currency=USD")
        bad    <- get("/budget/transactions?minAmountMinor=many")
        csv    <- get("/budget/export")
        none   <-
          server.call("DELETE", s"/budget/transfers/rejected/$unknown/$unknown", BudgetAll)
      } yield assertTrue(
        review.body.contains(""""waiting":0"""),
        found.status == 200,
        """"date":""".r.findAllIn(cal.body).size == 31,
        listed.status == 200,
        bad.status == 400,
        csv.headers.get("content-type").exists(_.startsWith("text/csv")),
        none.status == 404
      )
    },
    test("a suggested recurring transaction is accepted or rejected with the fields it came with") {
      // `[...]` of a field with a list of ids
      def list(reply: Reply, name: String) =
        s""""$name":(\\[[^\\]]*\\])""".r.findFirstMatchIn(reply.body).fold("")(_.group(1).nn)
      for {
        server <- TestApiServer.start()
        call    =
          (method: String, path: String, body: String) => server.call(method, path, BudgetAll, body)
        today           <- Clock.instant.map(_.atZone(java.time.ZoneOffset.UTC).nn.toLocalDate.nn)
        budgetAccountId <- call(
                             "POST",
                             "/budget/accounts",
                             """{"name":"Main","kind":"checking","currency":"USD"}"""
                           ).map(field(_, "id"))
        _ <- ZIO.foreachDiscard(List("Gym", "Shop"))(title =>
               ZIO.foreachDiscard(0 to 3)(week =>
                 call(
                   "POST",
                   "/budget/transactions",
                   s"""{"budgetAccountId":"$budgetAccountId","kind":"expense","amountMinor":500,"date":"${today
                       .minusDays(7L * week)}","title":"$title"}"""
                 )
               )
             )
        suggestions <- call("GET", "/budget/recurring-transactions/suggestions", "")
        rejected    <-
          call(
            "POST",
            "/budget/recurring-transactions/rejected",
            s"""{"budgetAccountId":"$budgetAccountId","txKind":"expense","title":"Shop","amountMinor":500}"""
          )
        gym     <- call("GET", "/budget/recurring-transactions/suggestions", "")
        created <-
          call(
            "POST",
            "/budget/recurring-transactions",
            s"""{"kind":"bill","title":"Gym","budgetAccountId":"$budgetAccountId","txKind":"expense","amountMinor":500,"frequency":"weekly",
               |"startDate":"${field(gym, "nextDue")}","pastTransactionIds":${list(
                gym,
                "transactionIds"
              )}}""".stripMargin
          )
        none <- call("GET", "/budget/recurring-transactions/suggestions", "")
        // Without `from` the list starts on 1 January, and in January some of them are older
        transactions <- call("GET", s"/budget/transactions?from=${today.minusDays(21)}", "")
        listed       <- call("GET", "/budget/recurring-transactions/rejected", "")
        restored     <-
          call("DELETE", s"/budget/recurring-transactions/rejected/${field(rejected, "id")}", "")
        shop <- call("GET", "/budget/recurring-transactions/suggestions", "")
      } yield assertTrue(
        "\"title\":\"(Gym|Shop)\"".r.findAllIn(suggestions.body).size == 2,
        rejected.status == 201,
        gym.body.contains("Gym"),
        !gym.body.contains("Shop"),
        created.status == 201,
        none.body == "[]",
        s""""recurringTransactionId":"${field(created, "id")}"""".r
          .findAllIn(transactions.body)
          .size == 4,
        listed.body.contains(field(rejected, "id")),
        restored.status == 204,
        shop.body.contains("Shop")
      )
    },
    test("what is posted in the books is answered as it is stored") {
      for {
        (database, server) <- withBooks
        call                = server.call(_, _, AccountingAll, _, "accountant-1")
        ids                <- database.transact(
                 sql"SELECT code, id::text FROM accounting.ledger_accounts"
                   .query[(String, String)]
                   .run()
                   .toMap
               )
        bank     = ids("1010")
        cash     = ids("1000")
        sales    = ids("4200")
        contact <- call("POST", "/accountant/contacts", customer).map(field(_, "id"))
        item    <- call(
                  "POST",
                  "/accountant/items",
                  """{"sku":"S-1","name":"Stock","kind":"inventory","costPriceMinor":100}"""
                ).map(field(_, "id"))
        entry <-
          call(
            "POST",
            "/accountant/ledger/entries",
            s"""{"date":"2026-01-10","currency":"USD","lines":[{"accountId":"$bank","side":"debit","amountMinor":500},{"accountId":"$sales","side":"credit","amountMinor":500}]}"""
          )
        reversal <- call(
                      "POST",
                      s"/accountant/ledger/entries/${field(entry, "id")}/reverse",
                      """{"date":"2026-01-11"}"""
                    )
        storedEntry <- call("GET", s"/accountant/ledger/entries/${field(entry, "id")}", "")
        invoice     <-
          call(
            "POST",
            "/accountant/invoices",
            s"""{"contactId":"$contact","date":"2026-01-10","lines":[{"description":"Work","quantity":1,"unitPriceMinor":5000,"accountId":"$sales"}]}"""
          )
        storedInvoice <- call("GET", s"/accountant/invoices/${field(invoice, "id")}", "")
        sent          <- call("POST", s"/accountant/invoices/${field(invoice, "id")}/sent", "{}")
        receipt       <-
          call(
            "POST",
            "/accountant/receipts",
            s"""{"contactId":"$contact","date":"2026-01-12","accountId":"$bank","allocations":[{"documentId":"${field(
                invoice,
                "id"
              )}","amountMinor":5000}]}"""
          )
        storedReceipt <- call("GET", s"/accountant/receipts/${field(receipt, "id")}", "")
        adjustment    <-
          call(
            "POST",
            "/accountant/inventory/adjustments",
            s"""{"itemId":"$item","date":"2026-01-10","quantity":2,"reason":"Found"}"""
          )
        rule <-
          call(
            "POST",
            "/accountant/banking/rules",
            s"""{"name":"R","applyTo":"both","conjunction":"all","conditions":[{"field":"description","operator":"contains","value":"x"}],"accountId":"$sales","autoCategorize":false}"""
          )
        transfer <-
          call(
            "POST",
            "/accountant/banking/transfers",
            s"""{"fromAccountId":"$bank","toAccountId":"$cash","amountMinor":100,"date":"2026-01-13"}"""
          )
        reconciliation <-
          call(
            "POST",
            "/accountant/reconciliations",
            s"""{"accountId":"$cash","periodStart":"2026-01-01","periodEnd":"2026-01-12","closingMinor":0}"""
          )
        closed <- call(
                    "POST",
                    s"/accountant/reconciliations/${field(reconciliation, "id")}/close",
                    ""
                  )
        lock <- call(
                  "PUT",
                  "/accountant/ledger/lock",
                  """{"lockThrough":"2025-12-31","reason":"Year"}"""
                )
        // See NanosecondCheck: an answer that was not read back from the database is an error 500
        answers = List(
                    entry,
                    reversal,
                    invoice,
                    sent,
                    receipt,
                    adjustment,
                    rule,
                    transfer,
                    reconciliation,
                    closed,
                    lock
                  )
      } yield assertTrue(
        answers.filter(_.status >= 300) == Nil,
        entry.body == storedEntry.body,
        field(invoice, "createdAt") == field(storedInvoice, "createdAt"),
        field(receipt, "createdAt") == field(storedReceipt, "createdAt"),
        field(closed, "status") == "closed",
        field(closed, "closedAt").nonEmpty
      )
    },
    test("an invoice, and the quantities, rates and entries that are refused") {
      def invoice(contact: String, account: String, quantity: String, rate: String = "") =
        s"""{"contactId":"$contact","date":"2026-01-10"$rate,"lines":[{"description":"Work","quantity":$quantity,"unitPriceMinor":5000,"accountId":"$account"}]}"""
      for {
        (database, server) <- withBooks
        call                = server.call(_, _, AccountingAll, _, "accountant-1")
        contact            <- call("POST", "/accountant/contacts", customer).map(field(_, "id"))
        account            <- database.transact(
                     sql"SELECT id::text FROM accounting.ledger_accounts WHERE code = '4200'"
                       .query[String]
                       .run()
                       .head
                   )
        made  <- call("POST", "/accountant/invoices", invoice(contact, account, "2"))
        zero  <- call("POST", "/accountant/invoices", invoice(contact, account, "0"))
        minus <- call("POST", "/accountant/invoices", invoice(contact, account, "-1"))
        rate  <- call(
                  "POST",
                  "/accountant/invoices",
                  invoice(contact, account, "1", ""","exchangeRate":-1""")
                )
        // Each number is allowed, and their product is not
        product <- call(
                     "POST",
                     "/accountant/invoices",
                     invoice(contact, account, "99999999999999", ""","exchangeRate":1000""")
                   )
        draft <- call("POST", "/accountant/invoices/drafts", invoice(contact, account, "3"))
        both  <- ZIO.foreachPar(1 to 6)(_ =>
                  call("POST", s"/accountant/drafts/${field(draft, "id")}/issue", "")
                )
        sheet <- call("GET", "/accountant/reports/trial-balance?asOf=2026-12-31", "")
        count <- database.transact(
                   sql"SELECT count(*) FROM accounting.documents".query[Long].run().head
                 )
      } yield assertTrue(
        made.status == 201,
        made.body.contains("INV-000001"),
        made.body.contains(""""totalMinor":10000"""),
        List(zero, minus, rate, product).map(_.status) == List(400, 400, 400, 400),
        product.body.contains("AmountTooLarge"),
        both.count(_.status == 201) == 1,
        both.count(_.status == 404) == 5,
        sheet.status == 200,
        count == 2L
      )
    },
    test("a body that is not the right JSON is refused without repeating it") {
      for {
        server <- TestApiServer.start()
        broken <- server.call("POST", "/budget/accounts", BudgetAll, "{\"name\":")
        wrong  <-
          server.call(
            "POST",
            "/budget/accounts",
            BudgetAll,
            newBudgetAccount.replace("checking", "<script>")
          )
      } yield assertTrue(
        broken.status == 400,
        wrong.status == 400,
        !wrong.body.contains("<script>")
      )
    },
    test("numbers and periods that are expensive to calculate with are refused at once") {
      val payment = """{"date":"2026-02-01","amount":1e1000000000}"""
      val fire    =
        """{"currentPortfolio":1000,"annualExpenses":100,"annualSavings":10,"currentAge":1,"horizonAge":120,"simulations":%s}"""
      for {
        (_, server) <- withBooks
        call         = server.call(_, _, PortfolioAll, _)
        debt        <- call("POST", "/portfolio/liabilities", loan)
        started     <- Clock.nanoTime
        huge        <-
          call("POST", s"/portfolio/liabilities/${field(debt, "id")}/payments", payment)
        long  <- call("GET", "/portfolio/history?from=1900-01-01&to=2200-12-31", "")
        early <- call("GET", "/portfolio/history?from=0001-01-01", "")
        many  <- call("POST", "/portfolio/planning/fire", fire.format("5001"))
        most  <- call("POST", "/portfolio/planning/fire", fire.format("5000"))
        run   <- server.call(
                 "POST",
                 "/accountant/recurring/run?asOf=2199-01-01",
                 AccountingAll,
                 user = "accountant-1"
               )
        ended <- Clock.nanoTime
      } yield assertTrue(
        huge.status == 400,
        huge.body.contains("too large"),
        long.status == 400,
        early.status == 400,
        many.status == 400,
        most.status == 200,
        run.status == 400,
        ended - started < 10.seconds.toNanos
      )
    },
    test("the metadata names every scope") {
      for {
        server <- TestApiServer.start()
        reply  <-
          TestHttpClient.send(server.port, "/.well-known/oauth-protected-resource/v1")
      } yield assertTrue(FeatureRoutes.Scopes.forall(scope => reply.body.contains(s"\"$scope\"")))
    }
  )

  private val database = suite("database")(
    test("the server cannot change what was posted, nor who is an accountant") {
      for {
        database <- TestDatabase.scoped()
        user      = database.config.user: String
        rights   <- database.transact(
                    sql"""SELECT t.name || ' ' || r.kind FROM unnest(ARRAY[
                            'journal_entries', 'journal_lines', 'inventory_moves', 'accountant']) AS t(name),
                            unnest(ARRAY['UPDATE', 'DELETE', 'TRUNCATE']) AS r(kind)
                          WHERE has_table_privilege($user, 'accounting.' || t.name, r.kind)
                          UNION ALL
                          SELECT 'accountant INSERT'
                          WHERE has_table_privilege($user, 'accounting.accountant', 'INSERT')"""
                      .query[String]
                      .run()
                      .toList
                  )
      } yield assertTrue(rights.isEmpty)
    },
    test("the server does not start without the tables of a feature") {
      for {
        database <- TestDatabase.scoped()
        _        <- database.transact(sql"DROP TABLE portfolio.watchlist".update.run())
        found    <- TestApiServer.start(database = Some(database)).either
      } yield assertTrue(
        found.left.toOption.exists(failure => s"$failure".contains("portfolio.watchlist"))
      )
    },
    test("the server does not start when the books are in another currency") {
      for {
        database <- TestDatabase.scoped()
        _        <- ZIO.scoped(TestApiServer.start(database = Some(database)))
        _        <- database.transact(
               sql"UPDATE accounting.ledger_accounts SET currency = 'EUR'".update.run()
             )
        found <- TestApiServer.start(database = Some(database)).either
      } yield assertTrue(
        found.left.toOption.exists(failure => s"$failure".contains("kept in EUR"))
      )
    }
  )

  def spec = suite("portfolio, budget and accounting over HTTP")(
    access,
    answers,
    database
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(3.minutes)

}
