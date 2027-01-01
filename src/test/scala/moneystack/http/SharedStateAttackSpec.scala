package moneystack.http

import java.util.Base64

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.testkit.{TestApiServer, TestUser}
import resourceserver.testkit.{TestDatabase, TestHttpClient, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply

/**
  * What a user with a valid token can do to others, to the server or to the rules of the features
  * without any id of somebody else: through sharing, through requests at the same moment, and with
  * input that is expensive to work on.
  */
object SharedStateAttackSpec extends ZIOSpecDefault {

  private val Scopes = "portfolio:read portfolio:write budget:read budget:write"

  private def id(reply: Reply): String =
    "\"id\":\"([^\"]+)\"".r
      .findFirstMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))
      .getOrElse("")

  private final class Users(server: TestResourceServer) {
    def as(name: String): TestUser = TestUser(server, name, Scopes)
  }

  private def encoded(text: String): String =
    Base64.getUrlEncoder.withoutPadding.encodeToString(text.getBytes("UTF-8"))

  private def newBudgetAccount(name: String, currency: String = "USD") =
    s"""{"name":"$name","kind":"checking","currency":"$currency"}"""

  private val year = "from=2026-01-01&to=2026-12-31"

  private val sharing = suite("sharing an account")(
    test("changes nothing for the other user before they accept, and they can leave") {
      val reports = List(
        "/budget/insights/balances",
        s"/budget/insights/summary?$year",
        s"/budget/transactions?$year",
        s"/budget/export?$year",
        "/budget/accounts"
      )
      for {
        users      <- TestApiServer.start().map(Users(_))
        (anna, eve) = (users.as("anna"), users.as("eve"))
        _          <- anna("POST", "/budget/accounts", newBudgetAccount("Mine"))
        // There is no rate for this currency, so a report with this account in it fails
        trap <- eve("POST", "/budget/accounts", newBudgetAccount("Trap", "XAF")).map(id)
        _    <-
          eve(
            "POST",
            "/budget/transactions",
            s"""{"budgetAccountId":"$trap","kind":"expense","amountMinor":1,"date":"2026-01-01","title":"T"}"""
          )
        before   <- ZIO.foreach(reports)(anna("GET", _))
        offered  <- eve("POST", s"/budget/accounts/$trap/shares", """{"userId":"anna"}""")
        after    <- ZIO.foreach(reports)(anna("GET", _))
        listed   <- anna("GET", "/budget/invitations")
        others   <- users.as("ben")("GET", "/budget/invitations")
        stolen   <- users.as("ben")("POST", s"/budget/invitations/$trap/accept")
        accepted <- anna("POST", s"/budget/invitations/$trap/accept")
        twice    <- anna("POST", s"/budget/invitations/$trap/accept")
        seen     <- anna("GET", "/budget/accounts")
        // Asking again is not a second invitation, which would come back after leaving
        _        <- eve("POST", s"/budget/accounts/$trap/shares", """{"userId":"anna"}""")
        none     <- anna("GET", "/budget/invitations")
        left     <- anna("DELETE", s"/budget/accounts/$trap/shares/anna")
        again    <- anna("DELETE", s"/budget/accounts/$trap/shares/anna")
        finally_ <- ZIO.foreach(reports)(anna("GET", _))
      } yield assertTrue(
        before.map(_.status).distinct == List(200),
        offered.status == 204,
        after.map(_.body) == before.map(_.body),
        listed.body.contains(trap),
        !listed.body.contains("XAF"),
        others.body == "[]",
        stolen.status == 404,
        accepted.status == 204,
        twice.status == 404,
        seen.body.contains(trap),
        none.body == "[]",
        left.status == 204,
        again.status == 404,
        finally_.map(_.body) == before.map(_.body)
      )
    },
    test("an invitation can be declined, and taken back by the owner") {
      for {
        users      <- TestApiServer.start().map(Users(_))
        (anna, eve) = (users.as("anna"), users.as("eve"))
        offered    <- eve("POST", "/budget/accounts", newBudgetAccount("W")).map(id)
        offer       = eve("POST", s"/budget/accounts/$offered/shares", """{"userId":"anna"}""")
        _          <- offer
        no         <- anna("DELETE", s"/budget/accounts/$offered/shares/anna")
        late       <- anna("POST", s"/budget/invitations/$offered/accept")
        _          <- offer
        back       <- eve("DELETE", s"/budget/accounts/$offered/shares/anna")
        later      <- anna("POST", s"/budget/invitations/$offered/accept")
      } yield assertTrue(
        (no.status, late.status) == (204, 404),
        (back.status, later.status) == (204, 404)
      )
    },
    test("someone who may read an account cannot change it, or pass it on") {
      for {
        users      <- TestApiServer.start().map(Users(_))
        (anna, ben) = (users.as("anna"), users.as("ben"))
        shared     <- anna("POST", "/budget/accounts", newBudgetAccount("Joint")).map(id)
        spent      <-
          anna(
            "POST",
            "/budget/transactions",
            s"""{"budgetAccountId":"$shared","kind":"expense","amountMinor":1,"date":"2026-01-01","title":"T"}"""
          ).map(id)
        _     <- anna("POST", s"/budget/accounts/$shared/shares", """{"userId":"ben"}""")
        _     <- ben("POST", s"/budget/invitations/$shared/accept")
        read  <- ben("GET", s"/budget/transactions?$year")
        tries <-
          ZIO.foreach(
            List(
              ("POST", s"/budget/accounts/$shared/archive", """{"archived":true}"""),
              ("POST", s"/budget/accounts/$shared/shares", """{"userId":"carl"}"""),
              ("DELETE", s"/budget/accounts/$shared/shares/carl", ""),
              ("POST", s"/budget/accounts/$shared/import", "date,title,amount\n2026-01-03,S,-5"),
              ("DELETE", s"/budget/transactions/$spent", ""),
              (
                "PUT",
                s"/budget/transactions/$spent",
                s"""{"budgetAccountId":"$shared","kind":"expense","amountMinor":2,"date":"2026-01-01","title":"T"}"""
              )
            )
          )((method, path, body) => ben(method, path, body))
        after <- anna("GET", s"/budget/transactions?$year")
      } yield assertTrue(
        read.body.contains(spent),
        tries.map(_.status).distinct == List(404),
        after.body == read.body
      )
    },
    test("the export of a shared account holds no formula for a spreadsheet") {
      for {
        users      <- TestApiServer.start().map(Users(_))
        (anna, eve) = (users.as("anna"), users.as("eve"))
        shared     <- eve("POST", "/budget/accounts", newBudgetAccount("@SUM(A1)")).map(id)
        _          <-
          ZIO.foreachDiscard(List("=HYPERLINK(A1)", "+1", "-1", "@x"))(text =>
            eve(
              "POST",
              "/budget/transactions",
              s"""{"budgetAccountId":"$shared","kind":"expense","amountMinor":1,"date":"2026-01-01","title":"$text","note":"\\t=1"}"""
            )
          )
        _    <- eve("POST", s"/budget/accounts/$shared/shares", """{"userId":"anna"}""")
        _    <- anna("POST", s"/budget/invitations/$shared/accept")
        csv  <- anna("GET", s"/budget/export?$year")
        cells = csv.body.linesIterator.drop(1).flatMap(_.split(",")).filter(_.nonEmpty).toList
      } yield assertTrue(
        cells.size == 28,
        cells.filter(cell => "=+-@\t\"".indexOf(cell.head.toInt) >= 0).isEmpty
      )
    }
  )

  private val assets = suite("assets")(
    test("one that a user adds changes nothing for others, whatever its symbol and currency") {
      def aapl(currency: String) =
        s"""{"symbol":"AAPL","name":"Apple","kind":"equity","currency":"$currency"}"""
      def bought(account: String, symbol: String, currency: String) =
        s"""{"accountId":"$account","symbol":"$symbol","kind":"buy","date":"2026-01-02","quantity":10,"unitPrice":5,"currency":"$currency"}"""
      val brokerage         = """{"name":"A","kind":"brokerage","currency":"USD"}"""
      def close(price: Int) = s"""[{"date":"2026-01-03","close":$price}]"""
      val holdings          = "/portfolio/holdings?asOf=2026-01-05"
      for {
        server     <- TestApiServer.start()
        users       = Users(server)
        (anna, eve) = (users.as("anna"), users.as("eve"))
        market      = server.call(_, _, "market-data:write", _, "loader")
        hers       <- anna("POST", "/portfolio/accounts", brokerage).map(id)
        taken      <- eve("POST", "/portfolio/assets", aapl("XAF")).map(id)
        priced     <- eve("PUT", s"/portfolio/own-assets/$taken/quotes", close(999))
        none       <- anna("GET", "/portfolio/assets")
        unknown    <- anna("POST", "/portfolio/activities", bought(hers, "AAPL", "USD"))
        // What the previous release sees as the symbol of Eve's
        byId   <- anna("POST", "/portfolio/activities", bought(hers, taken.replace("-", ""), "XAF"))
        own    <- anna("POST", "/portfolio/assets", aapl("USD"))
        buy    <- anna("POST", "/portfolio/activities", bought(hers, "AAPL", "USD"))
        _      <- anna("PUT", s"/portfolio/own-assets/${id(own)}/quotes", close(7))
        value  <- anna("GET", holdings)
        listed <- anna("GET", "/portfolio/assets")
        // The program that loads the prices for all users does not reach what is one user's
        refused1 <- market(
                      "PUT",
                      "/portfolio/quotes",
                      s"""[{"assetId":"$taken","date":"2026-01-03","close":1}]"""
                    )
        refused2 <- market(
                      "PUT",
                      s"/portfolio/assets/$taken/classifications/region",
                      """[{"category":"US","weightBps":1}]"""
                    )
      } yield assertTrue(
        priced.status == 200,
        none.body == "[]",
        (unknown.status, byId.status) == (400, 400),
        (own.status, buy.status) == (201, 201),
        value.body.contains("\"investments\":70"),
        listed.body.contains(id(own)),
        listed.body.contains("\"shared\":false"),
        !listed.body.contains(taken),
        (refused1.status, refused2.status) == (404, 404)
      )
    },
    test(
      "a shared one is for everybody, only the market data sets it, and nobody loses their own"
    ) {
      def aapl(currency: String) =
        s"""{"symbol":"AAPL","name":"Apple","kind":"equity","currency":"$currency"}"""
      def imported(user: TestUser, account: String, currency: String) =
        user(
          "POST",
          s"/portfolio/accounts/$account/import",
          s"date,type,symbol,quantity,price,currency\n2026-01-02,buy,AAPL,1,5,$currency"
        )
      val brokerage = """{"name":"A","kind":"brokerage","currency":"USD"}"""
      for {
        server     <- TestApiServer.start()
        users       = Users(server)
        (anna, ben) = (users.as("anna"), users.as("ben"))
        market      = server.call(_, _, "market-data:write", _, "loader")
        hers       <- anna("POST", "/portfolio/accounts", brokerage).map(id)
        his        <- ben("POST", "/portfolio/accounts", brokerage).map(id)
        own        <- anna("POST", "/portfolio/assets", aapl("EUR")).map(id)
        shared     <- market("POST", "/portfolio/shared-assets", aapl("USD"))
        twice      <- market("POST", "/portfolio/shared-assets", aapl("USD"))
        priced     <- market(
                    "PUT",
                    "/portfolio/quotes",
                    s"""[{"assetId":"${id(shared)}","date":"2026-01-03","close":1}]"""
                  )
        second  <- ben("POST", "/portfolio/assets", aapl("USD"))
        fromBen <- imported(ben, his, "USD")
        // Hers is in EUR, so this only works with her own
        fromAnna <- imported(anna, hers, "EUR")
        changed  <- ben(
                     "PUT",
                     s"/portfolio/own-assets/${id(shared)}/quotes",
                     """[{"date":"2026-01-03","close":9}]"""
                   )
        // Without `from` the list starts on 1 January of this year
        bens  <- ben("GET", "/portfolio/activities?from=2026-01-01")
        annas <- anna("GET", "/portfolio/activities?from=2026-01-01")
      } yield assertTrue(
        (shared.status, twice.status) == (201, 409),
        shared.body.contains("\"shared\":true"),
        priced.status == 200,
        second.status == 409,
        (fromBen.status, fromAnna.status) == (200, 200),
        changed.status == 404,
        bens.body.contains(id(shared)),
        annas.body.contains(own),
        !annas.body.contains(id(shared))
      )
    },
    test("the list comes in pages, and none is left out between two of them") {
      def body(symbol: String) =
        s"""{"symbol":"$symbol","name":"A","kind":"equity","currency":"USD"}"""
      def symbols(reply: Reply) =
        "\"symbol\":\"([^\"]+)\"".r
          .findAllMatchIn(reply.body)
          .flatMap(m => Option(m.group(1)))
          .toList
      for {
        server <- TestApiServer.start()
        anna    = Users(server).as("anna")
        _      <- ZIO.foreachDiscard(List("B", "D"))(s => anna("POST", "/portfolio/assets", body(s)))
        _      <-
          ZIO.foreachDiscard(List("A", "B", "C"))(s =>
            server.call("POST", "/portfolio/shared-assets", "market-data:write", body(s), "loader")
          )
        all    <- anna("GET", "/portfolio/assets")
        first  <- anna("GET", "/portfolio/assets?limit=2")
        second <- anna("GET", "/portfolio/assets?limit=2&after=B")
        last   <- anna("GET", "/portfolio/assets?limit=2&after=D")
        bad    <- anna("GET", "/portfolio/assets?after=%20")
      } yield assertTrue(
        symbols(all) == List("A", "B", "B", "C", "D"),
        // Both that are called B
        symbols(first) == List("A", "B", "B"),
        symbols(second) == List("C", "D"),
        last.body == "[]",
        bad.status == 400
      )
    }
  )

  private val sameMoment = suite("requests at the same moment")(
    test("shares are sold once") {
      def trade(account: String, kind: String, day: String) =
        s"""{"accountId":"$account","symbol":"ABC","kind":"$kind","date":"$day","quantity":10,"unitPrice":10,"currency":"USD"}"""
      for {
        anna <- TestApiServer.start().map(Users(_).as("anna"))
        _    <- anna(
               "POST",
               "/portfolio/assets",
               """{"symbol":"ABC","name":"A","kind":"equity","currency":"USD"}"""
             )
        account <- anna(
                     "POST",
                     "/portfolio/accounts",
                     """{"name":"A","kind":"brokerage","currency":"USD"}"""
                   ).map(id)
        _     <- anna("POST", "/portfolio/activities", trade(account, "buy", "2026-01-01"))
        sales <- ZIO.foreachPar(1 to 20)(_ =>
                   anna("POST", "/portfolio/activities", trade(account, "sell", "2026-01-02"))
                 )
        after <- anna("GET", "/portfolio/holdings")
      } yield assertTrue(
        sales.count(_.status == 201) == 1,
        sales.count(_.status == 409) == 19,
        after.status == 200
      )
    },
    test("a loan is paid off once") {
      for {
        anna <- TestApiServer.start().map(Users(_).as("anna"))
        owed <-
          anna(
            "POST",
            "/portfolio/liabilities",
            """{"kind":"personal","name":"L","currency":"USD","principal":1200,"annualRate":0,"termMonths":12,"startDate":"2026-01-01"}"""
          ).map(id)
        paid <- ZIO.foreachPar(1 to 20)(_ =>
                  anna(
                    "POST",
                    s"/portfolio/liabilities/$owed/payments",
                    """{"date":"2026-02-01","amount":1200,"principal":1200}"""
                  )
                )
      } yield assertTrue(
        paid.count(_.status == 201) == 1,
        paid.count(_.status == 400) == 19
      )
    }
  )

  private val expensive = suite("input that is expensive to work on")(
    test("documents that are nested at any depth are refused, and the server goes on") {
      for {
        server <- TestApiServer.start()
        call    = server.call("POST", "/budget/accounts", Scopes, _)
        // Closely spaced: the depth that breaks something depends on the size of the stack
        depths   = List(33, 100) ++ (250 to 6000 by 250) ++ List(16000, 32000)
        lists   <- ZIO.foreach(depths)(depth => call("[" * depth + "]" * depth))
        objects <- ZIO.foreach(depths.filter(_ <= 10000))(depth =>
                     call("""{"a":""" * depth + "1" + "}" * depth)
                   )
        inField <- ZIO.foreach(depths.filter(_ <= 10000))(depth =>
                     call(s"""{"name":${"[" * depth}${"]" * depth}}""")
                   )
        // Without a valid token
        strangers <- ZIO.foreach(100 to 3500 by 200) { depth =>
                       val header =
                         s"""{"alg":"ES256","typ":"at+jwt","x":${"[" * depth}${"]" * depth}}"""
                       val token = List(header, "{}", "a" * 64).map(encoded).mkString(".")
                       TestHttpClient
                         .send(server.port, "/me", List("Authorization" -> s"DPoP $token"))
                     }
        alive <- TestHttpClient.send(server.port, "/health/live")
      } yield assertTrue(
        (lists ++ objects ++ inField).map(_.status).distinct == List(400),
        strangers.map(_.status).distinct.toList == List(401),
        alive.status == 200
      )
    },
    test("automatic payments are not recorded for years to come, nor without a limit") {
      for {
        database <- TestDatabase.scoped()
        anna     <- TestApiServer.start(database = Some(database)).map(Users(_).as("anna"))
        main     <- anna("POST", "/budget/accounts", newBudgetAccount("Main")).map(id)
        _        <-
          anna(
            "POST",
            "/budget/recurring-transactions",
            s"""{"kind":"bill","title":"S","budgetAccountId":"$main","txKind":"expense","amountMinor":1,"frequency":"daily","startDate":"1900-01-01","autoPay":true}"""
          )
        future <- anna("POST", "/budget/recurring-transactions/process?asOf=2200-12-31")
        none   <- database.transact(
                  sql"SELECT count(*) FROM budget.transactions".query[Long].run().head
                )
        past <- anna("POST", "/budget/recurring-transactions/process")
      } yield assertTrue(
        (future.status, none) == (400, 0L),
        (past.status, past.body) == (200, """{"recorded":100}""")
      )
    }
  )

  private val headers = test("every answer tells browsers to treat it as data") {
    for {
      server  <- TestApiServer.start()
      refused <- TestHttpClient.send(server.port, "/budget/accounts")
      none    <- TestHttpClient.send(server.port, "/nothing")
      open    <- TestHttpClient.send(server.port, "/.well-known/oauth-protected-resource/v1")
      own     <- server.call("GET", "/budget/accounts", Scopes)
      csv     <- server.call("GET", "/budget/export", Scopes)
    } yield assertTrue(
      List(refused, none, open, own, csv).map(_.status) == List(401, 404, 200, 200, 200),
      List(refused, none, open, own, csv).forall(reply =>
        reply.headers.get("x-content-type-options").contains("nosniff") &&
          reply.headers
            .get("content-security-policy")
            .contains("default-src 'none'; frame-ancestors 'none'")
      ),
      List(own, csv).forall(reply =>
        reply.headers.get("cache-control").exists(_.toLowerCase.contains("no-store"))
      )
    )
  }

  def spec = suite("SharedStateAttackSpec")(sharing, assets, sameMoment, expensive, headers) @@
    TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(2.minutes)

}
