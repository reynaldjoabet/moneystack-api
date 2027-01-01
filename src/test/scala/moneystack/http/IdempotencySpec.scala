package moneystack.http

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.http.middleware.IdempotencyMiddleware
import moneystack.repository.{RequestKeyRepository, UserDatabase}
import moneystack.testkit.TestApiServer
import resourceserver.infra.PostgresDatabase
import resourceserver.testkit.{TestDatabase, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply

/**
  * That a request with an `Idempotency-Key` is done once, however often and however fast it is
  * sent.
  */
object IdempotencySpec extends ZIOSpecDefault {

  private final case class Fixture(database: TestDatabase, server: TestResourceServer) {

    def post(
        path: String,
        body: String,
        key: Option[String],
        user: String = "anna",
        scope: String = "budget:read budget:write",
        method: String = "POST"
    ): Task[Reply] =
      server.call(method, path, scope, body, user, key.map("Idempotency-Key" -> _).toList)

    def budgetAccount(user: String = "anna"): Task[String] =
      post("/budget/accounts", """{"name":"A","kind":"cash","currency":"USD"}""", None, user)
        .map(id)

    def count(from: String): UIO[Long] =
      database.transact(
        Frag(s"SELECT count(*) FROM $from", Nil, FragWriter.empty).query[Long].run().sum
      )

    def execute(statement: String): UIO[Unit] =
      database.transact { val _ = Frag(statement, Nil, FragWriter.empty).update.run() }

  }

  private def id(reply: Reply): String =
    "\"id\":\"([^\"]+)\"".r
      .findFirstMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))
      .getOrElse("")

  private def payment(budgetAccount: String, amount: Int = 500): String =
    s"""{"budgetAccountId":"$budgetAccount","kind":"expense","amountMinor":$amount,"date":"2026-01-02","title":"Rent"}"""

  private val fixture =
    for {
      database <- TestDatabase.scoped()
      server   <- TestApiServer.start(
                  Some(database)
                )
    } yield Fixture(database, server)

  def spec = suite("Idempotency-Key")(
    test("a payment that is sent again is there once, and gets the same answer") {
      for {
        found    <- fixture
        account  <- found.budgetAccount()
        first    <- found.post("/budget/transactions", payment(account), Some("\"a-1\""))
        second   <- found.post("/budget/transactions", payment(account), Some("\"a-1\""))
        otherKey <- found.post("/budget/transactions", payment(account), Some("\"a-2\""))
        without  <- found.post("/budget/transactions", payment(account), None)
        rows     <- found.count("budget.transactions")
      } yield assertTrue(
        first.status == 201 || first.status == 200,
        (second.status, second.body) == (first.status, first.body),
        second.headers.get("content-type") == first.headers.get("content-type"),
        id(otherKey) != id(first),
        id(without) != id(first),
        rows == 3L
      )
    },
    test("of 20 at the same moment one is done, and no answer shows another transaction") {
      for {
        found   <- fixture
        account <- found.budgetAccount()
        replies <- ZIO.foreachPar((1 to 20).toList)(_ =>
                     found.post("/budget/transactions", payment(account), Some("\"same\""))
                   )
        later <- found.post("/budget/transactions", payment(account), Some("\"same\""))
        rows  <- found.count("budget.transactions")
      } yield assertTrue(
        rows == 1L,
        replies.forall(reply => reply.status == later.status || reply.status == 409),
        replies.filter(_.status != 409).map(id).toSet == Set(id(later))
      )
    },
    test("a key is for one request: another body or address is refused") {
      for {
        found   <- fixture
        account <- found.budgetAccount()
        _       <- found.post("/budget/transactions", payment(account), Some("\"k\""))
        body    <- found.post("/budget/transactions", payment(account, 501), Some("\"k\""))
        address <- found.post("/budget/tags", """{"name":"T"}""", Some("\"k\""))
        rows    <- found.count("budget.transactions")
        tags    <- found.count("budget.tags")
      } yield assertTrue((body.status, address.status) == (422, 422), rows == 1L, tags == 0L)
    },
    test("two users can have the same key, and neither sees the answer of the other") {
      for {
        found  <- fixture
        annas  <- found.budgetAccount()
        bens   <- found.budgetAccount("ben")
        first  <- found.post("/budget/transactions", payment(annas), Some("\"k\""))
        second <- found.post("/budget/transactions", payment(bens), Some("\"k\""), "ben")
        // Word for word what Anna sent
        same <- found.post("/budget/transactions", payment(annas), Some("\"k\""), "carl")
        rows <- found.count("budget.transactions")
      } yield assertTrue(
        second.status == first.status,
        id(second) != id(first),
        same.status == 404,
        rows == 2L
      )
    },
    test("a request that was refused is done later, when it can be") {
      for {
        found   <- fixture
        account <- found.budgetAccount()
        asset    = """{"symbol":"T","name":"T","kind":"equity","currency":"USD"}"""
        add      =
          (key: Option[String]) =>
            found.post("/portfolio/assets", asset, key, scope = "portfolio:read portfolio:write")
        refused <- found.post("/budget/transactions", payment(account, 0), Some("\"k\""))
        keys    <- found.count("request_keys")
        right   <- found.post("/budget/transactions", payment(account), Some("\"k\""))
        first   <- add(None)
        twice   <- add(Some("\"t\""))
        _       <- found.execute("DELETE FROM portfolio.assets")
        now     <- add(Some("\"t\""))
      } yield assertTrue(
        refused.status == 400,
        keys == 0L,
        right.status < 300,
        first.status < 300,
        twice.status == 409,
        now.status < 300
      )
    },
    test("a request whose answer was lost is not done again") {
      for {
        found   <- fixture
        account <- found.budgetAccount()
        _       <- found.post("/budget/transactions", payment(account), Some("\"k\""))
        // As when the server stops after the change
        _     <- found.execute("UPDATE request_keys SET status = NULL, answer = NULL")
        lost  <- found.post("/budget/transactions", payment(account), Some("\"k\""))
        _     <- found.execute("UPDATE request_keys SET status = 201")
        large <- found.post("/budget/transactions", payment(account), Some("\"k\""))
        rows  <- found.count("budget.transactions")
      } yield assertTrue((lost.status, large.status) == (409, 409), rows == 1L)
    },
    test("a malformed key is refused, and only a POST has one") {
      val wrong =
        List("k", "\"", "\"\"", "\"a\"b\"", "'k'", "\"k\";a=1", s"\"${"k" * 256}\"", "\"\\\"\"")
      for {
        found   <- fixture
        account <- found.budgetAccount()
        refused <-
          ZIO.foreach(wrong)(key => found.post("/budget/transactions", payment(account), Some(key)))
        longest <- found.post(
                     "/budget/transactions",
                     payment(account),
                     Some(s"\"${"k" * 255}\"")
                   )
        file <- found.post(
                  s"/budget/transactions/${id(longest)}/attachments",
                  "x",
                  Some("\"f\"")
                )
        read <- found.post("/budget/accounts", "", Some("\"r\""), method = "GET")
        keys <- found.count("request_keys")
        rows <- found.count("budget.transactions")
      } yield assertTrue(
        refused.map(_.status) == wrong.map(_ => 400),
        longest.status < 300,
        file.status == 400,
        file.body.contains("Idempotency-Key"),
        read.status == 200,
        keys == 1L,
        rows == 1L
      )
    },
    test("it works for the books too, which belong to no user") {
      val entry = """{"name":"Customer","kind":"customer"}"""
      for {
        found  <- fixture
        _      <- found.execute("INSERT INTO accounting.accountant (subject) VALUES ('anna')")
        scope   = "accounting:read accounting:write"
        first  <- found.post("/accountant/contacts", entry, Some("\"c\""), scope = scope)
        second <- found.post("/accountant/contacts", entry, Some("\"c\""), scope = scope)
        rows   <- found.count("accounting.contacts")
      } yield assertTrue(first.status == 201, second.body == first.body, rows == 1L)
    },
    test("keys are removed after 24 hours, and not before") {
      for {
        found      <- fixture
        account    <- found.budgetAccount()
        _          <- found.post("/budget/transactions", payment(account), Some("\"old\""))
        _          <- found.execute("UPDATE request_keys SET created_at = now() - interval '25 hours'")
        _          <- found.post("/budget/transactions", payment(account), Some("\"new\""), "anna")
        repository <- PostgresDatabase
                        .scoped(found.database.config)
                        .flatMap(UserDatabase.make)
                        .map(RequestKeyRepository(_))
        _    <- IdempotencyMiddleware.removeOld(repository)
        left <- found.count("request_keys WHERE request_key = 'new'")
        all  <- found.count("request_keys")
      } yield assertTrue(left == 1L, all == 1L)
    }
  ) @@ TestAspect.withLiveClock

}
