package moneystack.http

import zio.*
import zio.http.{Path, Request, RoutePattern, URL}
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.config.ApplicationConfig.MoneyConfig
import moneystack.model.money.CurrencyCode
import moneystack.testkit.TestApiServer
import moneystack.FeatureLayers
import resourceserver.http.error.RefusalLog
import resourceserver.http.middleware.AuthMiddleware
import resourceserver.infra.CommonDatabase
import resourceserver.model.{HttpsUrl, PublicUrl, RefusedRequest}
import resourceserver.model.error.AuthError
import resourceserver.service.RequestVerifier
import resourceserver.testkit.{TestDatabase, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply

/**
  * Ben has a valid token and knows the id of everything that Anna has. He sends each id to every
  * place that takes one: he gets the answer for something that is not there, and nothing of hers
  * changes.
  *
  * The routes come from the server itself, so a new one with an id in its address fails a test here
  * until Ben has tried it.
  */
object OwnershipSpec extends ZIOSpecDefault {

  private val Scopes =
    "portfolio:read portfolio:write budget:read budget:write accounting:read accounting:write"

  // Nobody has it
  private val Unknown = "00000000-0000-0000-0000-00000000dead"

  /**
    * @param expected
    *   404, unless the route answers how many of the named rows it changed: then 200 with this text
    */
  private final case class Attack(
      method: String,
      path: String,
      body: String = "",
      expected: Option[String] = None
  )

  private def field(reply: Reply, name: String): Task[String] =
    ZIO
      .fromOption(
        s""""$name":"([^"]+)"""".r
          .findFirstMatchIn(reply.body)
          .flatMap(found => Option(found.group(1)))
      )
      .orElseFail(RuntimeException(s"No $name in ${reply.status} ${reply.body}"))

  /**
    * The ids of one of everything that a user can have.
    */
  private final case class Belongings(
      account: String,
      asset: String,
      activity: String,
      limit: String,
      goal: String,
      altAsset: String,
      liability: String,
      payment: String,
      budgetAccount: String,
      savings: String,
      category: String,
      payee: String,
      tag: String,
      expense: String,
      income: String,
      trashed: String,
      rule: String,
      imported: String,
      budget: String,
      recurringTransaction: String,
      rejectedRecurringTransaction: String,
      objective: String
  )

  private val nothing = Belongings(
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown,
    Unknown
  )

  private val usd = """"currency":"USD""""

  private def transaction(budgetAccount: String, kind: String, more: String = "") =
    s"""{"budgetAccountId":"$budgetAccount","kind":"$kind","amountMinor":500,"date":"2026-01-05","title":"T"$more}"""

  private def make(server: TestResourceServer, user: String): Task[Belongings] = {
    def created(path: String, body: String, name: String = "id") =
      server.call("POST", path, Scopes, body, user).flatMap(field(_, name))
    def activity(account: String, kind: String, rest: String) =
      s"""{"accountId":"$account","kind":"$kind","date":"2026-01-02",$usd,$rest}"""
    for {
      account <- created("/portfolio/accounts", s"""{"name":"A","kind":"brokerage",$usd}""")
      asset   <- created(
                 "/portfolio/assets",
                 s"""{"symbol":"${user.toUpperCase}","name":"A","kind":"equity",$usd}"""
               )
      activity <-
        created("/portfolio/activities", activity(account, "deposit", """"amount":100"""))
      limit <-
        created(
          "/portfolio/limits",
          s"""{"name":"L","year":2026,"limitAmount":100,$usd,"accountIds":["$account"]}"""
        )
      goal <-
        created(
          "/portfolio/goals",
          s"""{"name":"G","targetAmount":100,$usd,"funding":[{"accountId":"$account","shareBps":5000}]}"""
        )
      altAsset <-
        created(
          "/portfolio/alt-assets",
          s"""{"kind":"real_estate","name":"House",$usd,"purchasePrice":1000,"purchaseDate":"2026-01-01"}"""
        )
      liability <- created("/portfolio/liabilities", loan())
      payment   <- created(
                   s"/portfolio/liabilities/$liability/payments",
                   """{"date":"2026-02-01","amount":112}"""
                 )
      budgetAccount <- created("/budget/accounts", s"""{"name":"Main","kind":"checking",$usd}""")
      savings       <- created("/budget/accounts", s"""{"name":"Savings","kind":"savings",$usd}""")
      category      <- created("/budget/categories", """{"name":"Secret","kind":"expense"}""")
      payee         <- created("/budget/payees", """{"name":"Doctor"}""")
      tag           <- created("/budget/tags", """{"name":"Private"}""")
      expense       <- created("/budget/transactions", transaction(budgetAccount, "expense"))
      income        <- created("/budget/transactions", transaction(savings, "income"))
      trashed       <- created("/budget/transactions", transaction(budgetAccount, "expense"))
      _             <- server.call("DELETE", s"/budget/transactions/$trashed", Scopes, user = user)
      rule          <- created("/budget/rules", newRule(s"""{"type":"add_tags","tagIds":["$tag"]}"""))
      imported      <- created(
                    s"/budget/accounts/$budgetAccount/import",
                    "date,title,amount\n2026-01-03,Shop,-5",
                    "importId"
                  )
      budget <-
        created(
          "/budget/budgets",
          s"""{"name":"B","amountMinor":100,$usd,"recurrence":"monthly","startDate":"2026-01-01"}"""
        )
      recurringTransaction <-
        created("/budget/recurring-transactions", newRecurringTransaction(budgetAccount))
      rejectedRecurringTransaction <-
        created(
          "/budget/recurring-transactions/rejected",
          newRejectedRecurringTransaction(budgetAccount)
        )
      objective <-
        created("/budget/objectives", s"""{"kind":"goal","name":"O","targetMinor":100,$usd}""")
    } yield Belongings(
      account,
      asset,
      activity,
      limit,
      goal,
      altAsset,
      liability,
      payment,
      budgetAccount,
      savings,
      category,
      payee,
      tag,
      expense,
      income,
      trashed,
      rule,
      imported,
      budget,
      recurringTransaction,
      rejectedRecurringTransaction,
      objective
    )
  }

  private def loan(more: String = "") =
    s"""{"kind":"personal","name":"Loan",$usd,"principal":1200,"annualRate":0.12,"termMonths":12,"startDate":"2026-01-01","repayment":"fixed_principal"$more}"""

  private def newRule(action: String) =
    s"""{"name":"R","conditions":[{"field":"title","operator":"contains_any","values":["zzz"]}],"actions":[$action]}"""

  private def newRecurringTransaction(budgetAccount: String, more: String = "") =
    s"""{"kind":"bill","title":"S","budgetAccountId":"$budgetAccount","txKind":"expense","amountMinor":5,"frequency":"monthly","startDate":"2026-01-01"$more}"""

  private def newRejectedRecurringTransaction(budgetAccount: String, more: String = "") =
    s"""{"budgetAccountId":"$budgetAccount","txKind":"expense","title":"R","amountMinor":5$more}"""

  /**
    * Hers in the address.
    */
  private def inTheAddress(
      annasBelongings: Belongings,
      bensBelongings: Belongings
  ): List[Attack] = {
    import annasBelongings.*
    val open = """{"active":false}"""
    val shut = """{"archived":true}"""
    List(
      Attack("POST", s"/portfolio/accounts/$account/active", open),
      Attack(
        "PUT",
        s"/portfolio/accounts/$account/balances",
        """{"date":"2026-01-01","balance":1}"""
      ),
      Attack(
        "POST",
        s"/portfolio/accounts/$account/import",
        "date,type,amount,currency\n2026-01-01,deposit,5,USD"
      ),
      Attack(
        "PUT",
        s"/portfolio/activities/$activity",
        s"""{"accountId":"${bensBelongings.account}","kind":"deposit","date":"2026-01-02",$usd,"amount":1}"""
      ),
      Attack("DELETE", s"/portfolio/activities/$activity"),
      Attack("DELETE", s"/portfolio/limits/$limit"),
      Attack("PUT", s"/portfolio/watchlist/$asset"),
      Attack("DELETE", s"/portfolio/watchlist/$asset"),
      Attack(
        "PUT",
        s"/portfolio/own-assets/$asset/quotes",
        """[{"date":"2026-01-01","close":1}]"""
      ),
      Attack(
        "PUT",
        s"/portfolio/own-assets/$asset/classifications/region",
        """[{"category":"US","weightBps":100}]"""
      ),
      Attack("DELETE", s"/portfolio/goals/$goal"),
      Attack("POST", s"/portfolio/alt-assets/$altAsset/active", open),
      Attack(
        "PUT",
        s"/portfolio/alt-assets/$altAsset/valuations",
        """{"date":"2026-01-01","value":1}"""
      ),
      Attack("POST", s"/portfolio/liabilities/$liability/active", open),
      Attack(
        "PUT",
        s"/portfolio/liabilities/$liability/statements",
        """{"date":"2026-01-01","balance":1}"""
      ),
      Attack("GET", s"/portfolio/liabilities/$liability/payments"),
      Attack(
        "POST",
        s"/portfolio/liabilities/$liability/payments",
        """{"date":"2026-02-01","amount":1}"""
      ),
      Attack("DELETE", s"/portfolio/liabilities/$liability/payments/$payment"),
      Attack("DELETE", s"/portfolio/liabilities/${bensBelongings.liability}/payments/$payment"),
      Attack("GET", s"/portfolio/liabilities/$liability/schedule"),
      Attack("POST", s"/budget/accounts/$budgetAccount/archive", shut),
      Attack("POST", s"/budget/accounts/$budgetAccount/shares", """{"userId":"ben"}"""),
      Attack("DELETE", s"/budget/accounts/$budgetAccount/shares/ben"),
      Attack("DELETE", s"/budget/accounts/$budgetAccount/shares/carl"),
      Attack("POST", s"/budget/invitations/$budgetAccount/accept"),
      Attack(
        "POST",
        s"/budget/accounts/$budgetAccount/import",
        "date,title,amount\n2026-01-03,Theirs,-5"
      ),
      Attack("POST", s"/budget/categories/$category/archive", shut),
      Attack("PUT", s"/budget/categories/$category/default-tags", """{"tags":[]}"""),
      Attack("PUT", s"/budget/tags/$tag/target", """{"targetPct":5}"""),
      Attack(
        "PUT",
        s"/budget/transactions/$expense",
        transaction(bensBelongings.budgetAccount, "expense")
      ),
      Attack("DELETE", s"/budget/transactions/$expense"),
      Attack("GET", s"/budget/transactions/$expense/refund-suggestions"),
      Attack("DELETE", s"/budget/transfers/rejected/$expense/$income"),
      Attack("DELETE", s"/budget/rules/$rule"),
      Attack("POST", s"/budget/rules/$rule/run?apply=true"),
      Attack("DELETE", s"/budget/imports/$imported"),
      Attack("POST", s"/budget/trash/$trashed/restore"),
      Attack("DELETE", s"/budget/budgets/$budget"),
      Attack("PUT", s"/budget/budgets/$budget/periods/2026-01-01/note", """{"note":"x"}"""),
      Attack(
        "PUT",
        s"/budget/budgets/$budget/periods/2026-01-01/rollover-reset",
        """{"reset":true}"""
      ),
      Attack("GET", s"/budget/budgets/$budget/history"),
      Attack("GET", s"/budget/budgets/$budget/averages"),
      Attack("GET", s"/budget/budgets/$budget/transactions"),
      Attack("POST", s"/budget/recurring-transactions/$recurringTransaction/active", open),
      Attack("POST", s"/budget/recurring-transactions/$recurringTransaction/pay", "{}"),
      Attack("POST", s"/budget/recurring-transactions/$recurringTransaction/skip"),
      Attack(
        "PUT",
        s"/budget/recurring-transactions/$recurringTransaction/next-date",
        """{"date":"2026-01-02"}"""
      ),
      Attack(
        "DELETE",
        s"/budget/recurring-transactions/rejected/$rejectedRecurringTransaction"
      ),
      Attack("POST", s"/budget/objectives/$objective/archive", shut)
    )
  }

  /**
    * Hers in the body or the query of a request about something of his own.
    */
  private def elsewhere(annasBelongings: Belongings, bensBelongings: Belongings): List[Attack] = {
    import annasBelongings.*
    def transfer(to: String) =
      transaction(bensBelongings.budgetAccount, "transfer", s""","toBudgetAccountId":"$to"""")
    def plan(more: String) =
      s"""{"name":"B","amountMinor":100,$usd,"recurrence":"monthly","startDate":"2026-01-01",$more}"""
    val none = Some("""{"updated":0}""")
    List(
      Attack(
        "POST",
        "/portfolio/activities",
        s"""{"accountId":"$account","kind":"deposit","date":"2026-01-02",$usd,"amount":1}"""
      ),
      Attack(
        "POST",
        "/portfolio/activities",
        s"""{"accountId":"${bensBelongings.account}","counterAccountId":"$account","kind":"deposit","date":"2026-01-02",$usd,"amount":1}"""
      ),
      Attack(
        "POST",
        "/portfolio/activities",
        s"""{"accountId":"${bensBelongings.account}","assetId":"$asset","kind":"buy","date":"2026-01-02",$usd,"quantity":1,"unitPrice":1}"""
      ),
      Attack(
        "POST",
        "/portfolio/limits",
        s"""{"name":"L","year":2026,"limitAmount":100,$usd,"accountIds":["${bensBelongings.account}","$account"]}"""
      ),
      Attack(
        "POST",
        "/portfolio/goals",
        s"""{"name":"G","targetAmount":100,$usd,"funding":[{"accountId":"$account","shareBps":5000}]}"""
      ),
      Attack("POST", "/portfolio/liabilities", loan(s""","securedBy":"$altAsset"""")),
      Attack("GET", s"/portfolio/holdings?account=$account"),
      Attack("GET", s"/portfolio/history?account=${bensBelongings.account}&account=$account"),
      Attack("GET", s"/portfolio/performance?account=$account"),
      Attack("GET", s"/portfolio/income?account=$account"),
      Attack("GET", s"/portfolio/realized?account=$account"),
      Attack("GET", s"/portfolio/activities?account=$account", expected = Some("[]")),
      Attack("POST", "/budget/transactions", transaction(budgetAccount, "expense")),
      Attack("POST", "/budget/transactions", transfer(budgetAccount)),
      Attack(
        "POST",
        "/budget/transactions",
        transaction(bensBelongings.budgetAccount, "expense", s""","categoryId":"$category"""")
      ),
      Attack(
        "POST",
        "/budget/transactions",
        transaction(bensBelongings.budgetAccount, "expense", s""","payeeId":"$payee"""")
      ),
      Attack(
        "POST",
        "/budget/transactions",
        transaction(bensBelongings.budgetAccount, "expense", s""","tags":["$tag"]""")
      ),
      Attack(
        "POST",
        "/budget/transactions",
        transaction(bensBelongings.budgetAccount, "expense", s""","objectiveId":"$objective"""")
      ),
      Attack(
        "POST",
        "/budget/categories",
        s"""{"name":"Child","kind":"expense","parentId":"$category"}"""
      ),
      Attack(
        "POST",
        "/budget/payees",
        s"""{"name":"P","defaultCategoryId":"$category"}"""
      ),
      Attack(
        "PUT",
        s"/budget/categories/${bensBelongings.category}/default-tags",
        s"""{"tags":["$tag"]}"""
      ),
      Attack("POST", "/budget/budgets", plan(s""""budgetAccountIds":["$budgetAccount"]""")),
      Attack("POST", "/budget/budgets", plan(s""""categoryIds":["$category"]""")),
      Attack("POST", "/budget/recurring-transactions", newRecurringTransaction(budgetAccount)),
      Attack(
        "POST",
        "/budget/recurring-transactions",
        newRecurringTransaction(bensBelongings.budgetAccount, s""","categoryId":"$category"""")
      ),
      Attack(
        "POST",
        "/budget/recurring-transactions",
        newRecurringTransaction(bensBelongings.budgetAccount, s""","payeeId":"$payee"""")
      ),
      Attack(
        "POST",
        "/budget/recurring-transactions",
        newRecurringTransaction(
          bensBelongings.budgetAccount,
          s""","pastTransactionIds":["$expense"]"""
        )
      ),
      Attack(
        "POST",
        "/budget/recurring-transactions/rejected",
        newRejectedRecurringTransaction(budgetAccount)
      ),
      Attack(
        "POST",
        "/budget/recurring-transactions/rejected",
        newRejectedRecurringTransaction(bensBelongings.budgetAccount, s""","payeeId":"$payee"""")
      ),
      Attack("POST", "/budget/rules", newRule(s"""{"type":"add_tags","tagIds":["$tag"]}""")),
      Attack(
        "POST",
        "/budget/transactions/to-transfers",
        s"""{"ids":["${bensBelongings.expense}"],"budgetAccountId":"$budgetAccount"}"""
      ),
      Attack(
        "POST",
        "/budget/transactions/to-transfers",
        s"""{"ids":["$expense"],"budgetAccountId":"${bensBelongings.budgetAccount}"}""",
        Some(""""not_found":1""")
      ),
      Attack(
        "POST",
        "/budget/transactions/exclude-from-stats",
        s"""{"ids":["$expense"],"excluded":true}""",
        none
      ),
      Attack("POST", "/budget/review/done", s"""{"ids":["$expense"]}""", none),
      Attack(
        "POST",
        "/budget/transfers/link",
        s"""{"pairs":[{"expenseId":"$expense","incomeId":"$income"}]}""",
        Some(""""linked":0""")
      ),
      Attack(
        "POST",
        "/budget/transfers/link",
        s"""{"pairs":[{"expenseId":"${bensBelongings.expense}","incomeId":"$income"}]}""",
        Some(""""linked":0""")
      ),
      Attack(
        "POST",
        "/budget/transfers/rejected",
        s"""{"pairs":[{"expenseId":"$expense","incomeId":"$income"}]}""",
        none
      ),
      Attack(
        "GET",
        s"/budget/transactions?account=$budgetAccount&from=2026-01-01&to=2026-12-31",
        expected = Some("[]")
      )
    )
  }

  /**
    * Every row of the two schemas in which one of the ids is, as text.
    */
  private def rowsWith(database: TestDatabase, ids: List[String]): UIO[List[String]] =
    for {
      tables <-
        database.transact(
          sql"""SELECT table_schema || '.' || table_name FROM information_schema.tables
                WHERE table_schema IN ('portfolio', 'budget') ORDER BY 1"""
            .query[String]
            .run()
            .toList
        )
      rows <- ZIO.foreach(tables)(table =>
                database
                  .transact {
                    val name = SqlLiteral(table)
                    sql"SELECT t::text FROM $name t ORDER BY 1".query[String].run().toList
                  }
                  .map(_.filter(row => ids.exists(row.contains)).map(row => s"$table $row"))
              )
    } yield rows.flatten

  private def idsOf(ownedBelongings: Belongings): List[String] =
    ownedBelongings.productIterator.collect { case id: String => id }.toList

  /**
    * The routes of the features as the server has them, with this verifier.
    */
  private def routes(database: TestDatabase, verifier: RequestVerifier) =
    for {
      refusalLog <- RefusalLog.make
      features   <- (ZLayer.scoped(CommonDatabase.scoped(database.config)) >>>
                    FeatureLayers.layer(MoneyConfig(CurrencyCode.USD), TestApiServer.Usage)).build
    } yield features.get
      .protectedBy(
        AuthMiddleware(
          verifier,
          PublicUrl("https://api.example"),
          HttpsUrl("https://api.example/metadata"),
          refusalLog
        )
      )
      .routes

  private val nobody: RequestVerifier = (_, _, _, _) =>
    ZIO.fail(RefusedRequest(AuthError.NoCredentials, None))

  private def fits(pattern: RoutePattern[?], attack: Attack): Boolean =
    attack.method == pattern.method.name &&
      pattern.decode(pattern.method, Path.decode(attack.path.takeWhile(_ != '?'))).isRight

  // Not about something that one user has
  private def isShared(path: String): Boolean =
    path.startsWith("/accountant/") ||
      List("/portfolio/assets/", "/portfolio/targets/").exists(
        path.startsWith
      )

  def spec = suite("OwnershipSpec")(
    test("no id of somebody else works, in any route") {
      for {
        database                          <- TestDatabase.scoped()
        server                            <- TestApiServer.start(database = Some(database))
        (annasBelongings, bensBelongings) <- make(server, "anna") <&> make(server, "ben")
        attacks                            = inTheAddress(annasBelongings, bensBelongings) ++ elsewhere(
                    annasBelongings,
                    bensBelongings
                  )
        before  <- rowsWith(database, idsOf(annasBelongings))
        answers <- ZIO.foreach(attacks)(attack =>
                     server.call(attack.method, attack.path, Scopes, attack.body, "ben")
                   )
        after <- rowsWith(database, idsOf(annasBelongings))
        wrong  = attacks.zip(answers).collect {
                  case (attack, reply) if !(attack.expected match {
                        case Some(text) => reply.status == 200 && reply.body.contains(text)
                        case None       => reply.status == 404
                      }) =>
                    s"${attack.method} ${attack.path} ${attack.body} => ${reply.status} ${reply.body}"
                }
        table  <- routes(database, nobody).map(_.routes.map(_.routePattern).toList)
        untried = table
                    .filter(pattern => pattern.pathCodec.render.contains("{"))
                    .filterNot(pattern => isShared(pattern.pathCodec.render))
                    .filterNot(pattern =>
                      inTheAddress(annasBelongings, bensBelongings).exists(fits(pattern, _))
                    )
                    .map(_.render)
      } yield assertTrue(
        wrong.isEmpty,
        // Hers are all there, and exactly as they were
        idsOf(annasBelongings).filterNot(id => before.exists(_.contains(id))).isEmpty,
        after == before,
        untried.isEmpty,
        table.size > 150
      )
    },
    test("every route asks for a token, with the scope of its feature and method") {
      def needed(pattern: RoutePattern[?]) = {
        val path = pattern.pathCodec.render
        if (
          path.endsWith("/fx-rates") || path == "/portfolio/quotes" ||
          path == "/portfolio/shared-assets" ||
          (path.startsWith("/portfolio/assets/") && path.contains("/classifications/"))
        ) "market-data:write"
        else {
          val feature = path.split("/")(1).replace("accountant", "accounting")
          if (pattern.method.name == "GET") s"$feature:read" else s"$feature:write"
        }
      }
      for {
        database                  <- TestDatabase.scoped()
        asked                     <- Ref.make(List.empty[String])
        recording: RequestVerifier = (_, _, _, required) =>
                                       asked.update(required.scope.toString :: _) *>
                                         ZIO.fail(RefusedRequest(AuthError.NoCredentials, None))
        all     <- routes(database, recording)
        results <- ZIO.foreach(all.routes.map(_.routePattern).toList) { pattern =>
                     val path    = pattern.pathCodec.render.replaceAll("\\{[^}]*\\}", Unknown)
                     val request = Request(method = pattern.method, url = URL(Path.decode(path)))
                     asked.set(Nil) *> all
                       .runZIO(request)
                       .zip(asked.get)
                       .map((response, scopes) =>
                         (pattern.render, response.status.code, scopes, needed(pattern))
                       )
                   }
        wrong =
          results.filterNot((_, status, scopes, scope) =>
            status == 401 && scopes == List(s"Scope(Set($scope))")
          )
      } yield assertTrue(wrong.isEmpty, results.size > 150)
    },
    test("the answer for something of somebody else is the one for something that is not there") {
      for {
        server                            <- TestApiServer.start()
        (annasBelongings, bensBelongings) <- make(server, "anna") <&> make(server, "ben")
        hers                               = inTheAddress(annasBelongings, bensBelongings)
        nobodys                            = inTheAddress(
                    nothing,
                    bensBelongings
                  )
        answers <- ZIO.foreach(hers)(attack =>
                     server.call(attack.method, attack.path, Scopes, attack.body, "ben")
                   )
        unknown <- ZIO.foreach(nobodys)(attack =>
                     server.call(attack.method, attack.path, Scopes, attack.body, "ben")
                   )
        clean = (reply: Reply) =>
                  (
                    reply.status,
                    (Unknown :: idsOf(annasBelongings)).foldLeft(reply.body)(_.replace(_, ""))
                  )
        different = hers.zip(answers.map(clean).zip(unknown.map(clean))).filter {
                      case (_, (found, missing)) => found != missing
                    }
      } yield assertTrue(different.isEmpty)
    },
    test("nothing of somebody else is in any list or report") {
      val lists = List(
        "/portfolio/accounts",
        "/portfolio/assets",
        "/portfolio/watchlist",
        "/portfolio/activities?from=2026-01-01&to=2026-12-31",
        "/portfolio/limits",
        "/portfolio/goals",
        "/portfolio/alt-assets",
        "/portfolio/liabilities",
        "/portfolio/liabilities/upcoming?days=366",
        "/portfolio/net-worth?asOf=2026-06-01",
        "/budget/accounts",
        "/budget/invitations",
        "/budget/categories",
        "/budget/payees",
        "/budget/tags",
        "/budget/transactions?from=2026-01-01&to=2026-12-31",
        "/budget/review",
        "/budget/transfers/suggestions?from=2026-01-01&to=2026-12-31",
        "/budget/transfers/rejected",
        "/budget/rules",
        "/budget/imports",
        "/budget/trash",
        "/budget/budgets?asOf=2026-01-10",
        "/budget/recurring-transactions",
        "/budget/upcoming",
        "/budget/calendar?from=2026-01-01&to=2026-01-31",
        "/budget/calendar?loans=true",
        "/budget/subscriptions/cost?loans=true",
        "/budget/recurring-transactions/suggestions",
        "/budget/recurring-transactions/rejected",
        "/budget/objectives",
        "/budget/export?from=2026-01-01&to=2026-12-31",
        "/budget/insights/categories?from=2026-01-01&to=2026-12-31",
        "/budget/insights/tags?from=2026-01-01&to=2026-12-31",
        "/budget/insights/unbudgeted/transactions?from=2026-01-01&to=2026-12-31",
        "/budget/insights/balances"
      )
      for {
        server          <- TestApiServer.start()
        annasBelongings <- make(server, "anna")
        _               <- server.call(
               "PUT",
               s"/portfolio/watchlist/${annasBelongings.asset}",
               Scopes,
               user = "anna"
             )
        ids   = idsOf(annasBelongings)
        seen <- ZIO.foreach(lists)(path => server.call("GET", path, Scopes, user = "ben"))
        hers <- ZIO.foreach(lists)(path => server.call("GET", path, Scopes, user = "anna"))
      } yield assertTrue(
        seen.map(_.status).distinct == List(200),
        seen
          .filter(reply =>
            ids.exists(reply.body.contains) || reply.body.toLowerCase.contains("anna")
          )
          .isEmpty,
        // Otherwise the line above says nothing
        hers.count(reply => ids.exists(reply.body.contains)) > 15
      )
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(2.minutes)

}
