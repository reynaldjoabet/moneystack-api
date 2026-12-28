package moneystack.http

import zio.*
import zio.test.*

import moneystack.testkit.TestApiServer
import resourceserver.testkit.TestHttpClient.Reply
import resourceserver.testkit.TestResourceServer

object ExpensiveInputAttackSpec extends ZIOSpecDefault {

  private val Scopes = "portfolio:read portfolio:write budget:read budget:write"

  private def id(reply: Reply): String =
    "\"id\":\"([^\"]+)\"".r
      .findFirstMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))
      .getOrElse("")

  private final class User(server: TestResourceServer, name: String) {
    def apply(m: String, p: String, b: String = ""): Task[Reply] = server.call(m, p, Scopes, b, name)
  }
  private def call(server: TestResourceServer, user: String) = User(server, user)

  private def say(what: String, took: Duration, reply: Reply) =
    ZIO.debug(s"PROBE $what: ${took.toMillis} ms, ${reply.status} ${reply.body.take(160)}")

  def spec = suite("probes")(
    test("rules") {
      for {
        server <- TestApiServer.start()
        eve     = call(server, "eve")
        w      <- eve("POST", "/budget/wallets", """{"name":"W","kind":"checking","currency":"USD"}""").map(id)
        keys    = (0 until 20).map(n => s""""${"a" * 31}${('b' + n).toChar}${"a" * 32}"""").mkString(",")
        cond    = s"""{"type":"text","field":"note","op":"contains_any","values":[$keys]}"""
        rule    = s"""{"name":"R","matchAll":false,"conditions":[${List.fill(10)(cond).mkString(",")}],"actions":[{"type":"exclude_from_stats"}]}"""
        first  <- eve("POST", "/budget/rules", rule)
        _      <- ZIO.debug(first.toString.take(300))
        _      <- ZIO.foreachDiscard(1 to 19)(_ => eve("POST", "/budget/rules", rule))
        tx      = s"""{"walletId":"$w","kind":"expense","amountMinor":1,"date":"2026-01-01","title":"T","note":"${"a" * 8000}"}"""
        (t, r) <- eve("POST", "/budget/transactions", tx).timed
        _      <- say("one transaction, 20 rules", t, r)
      } yield assertCompletes
    },
    test("search") {
      for {
        server <- TestApiServer.start()
        eve     = call(server, "eve")
        w      <- eve("POST", "/budget/wallets", """{"name":"W","kind":"checking","currency":"USD"}""").map(id)
        tx      = s"""{"walletId":"$w","kind":"expense","amountMinor":1,"date":"2026-01-01","title":"T","note":"${"a" * 8000}"}"""
        _      <- ZIO.foreachParDiscard(1 to 40)(_ => eve("POST", "/budget/transactions", tx))
        (t, r) <- eve("GET", s"/budget/transactions?from=2026-01-01&to=2026-01-02&q=${"a" * 1500}b${"a" * 1500}").timed
        _      <- say("search in 40 notes", t, r)
      } yield assertCompletes
    },
    test("tags") {
      for {
        server <- TestApiServer.start()
        eve     = call(server, "eve")
        w      <- eve("POST", "/budget/wallets", """{"name":"W","kind":"checking","currency":"USD"}""").map(id)
        tags   <- ZIO.foreachPar((1 to 1000).toList)(n => eve("POST", "/budget/tags", s"""{"name":"t$n"}""").map(id)).withParallelism(16)
        c      <- eve("POST", "/budget/categories", """{"name":"C","kind":"expense"}""").map(id)
        d      <- eve("PUT", s"/budget/categories/$c/default-tags", s"""{"tagIds":[${tags.map(t => s""""$t"""").mkString(",")}]}""")
        _      <- ZIO.debug(s"PROBE default tags ${d.status} ${d.body.take(200)}")
        csv     = "date,type,amount,category,title\n" + (1 to 1000).map(n => s"2026-01-01,expense,$n,C,x$n").mkString("\n")
        (t, r) <- eve("POST", s"/budget/wallets/$w/import", csv).timed
        _      <- say("import of 1000 rows with 1000 tags", t, r)
        (u, l) <- eve("GET", "/budget/export?from=2026-01-01&to=2026-01-02").timed
        _      <- ZIO.debug(s"PROBE export ${l.status}: ${u.toMillis} ms, ${l.body.length} characters")
      } yield assertCompletes
    },
    test("symbols") {
      for {
        server <- TestApiServer.start()
        eve     = call(server, "eve")
        anna    = call(server, "anna")
        taken  <- eve("POST", "/portfolio/assets", """{"symbol":"AAPL","name":"Apple","kind":"stock","currency":"XAF"}""")
        own    <- anna("POST", "/portfolio/assets", """{"symbol":"AAPL","name":"Apple","kind":"stock","currency":"USD"}""")
        acc    <- anna("POST", "/portfolio/accounts", """{"name":"A","kind":"brokerage","currency":"USD"}""")
        buy    <- anna("POST", s"/portfolio/accounts/${id(acc)}/import", "date,type,symbol,quantity,price,currency\n2026-01-02,buy,AAPL,1,100,USD")
        _      <- ZIO.debug(s"PROBE symbols: ${taken.status} ${taken.body.take(150)} | ${own.status} ${own.body} | ${acc.status} | ${buy.status} ${buy.body.take(300)}")
      } yield assertCompletes
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(2.minutes)

}
