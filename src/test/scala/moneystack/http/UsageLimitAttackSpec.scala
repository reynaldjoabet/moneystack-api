package moneystack.http

import java.net.{InetSocketAddress, Socket}
import java.nio.charset.StandardCharsets.US_ASCII

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.config.usage.UsageConfig
import moneystack.model.usage.StorageUnits
import moneystack.repository.portfolio.MarketRepository
import moneystack.testkit.TestApiServer
import resourceserver.model.RequestLimit
import resourceserver.testkit.{TestDatabase, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply

/**
  * What one user with a valid token can do to all others by taking too much: places, memory, the
  * catalogue that everybody shares, or the attention of somebody else.
  */
object UsageLimitAttackSpec extends ZIOSpecDefault {

  private val Scopes = "portfolio:read portfolio:write budget:read budget:write"

  private final class User(server: TestResourceServer, name: String) {

    def apply(method: String, path: String, body: String = ""): Task[Reply] =
      server.call(method, path, Scopes, body, name)

  }

  /**
    * Asks, and reads only the first line of the answer.
    */
  private def stalled(
      server: TestResourceServer,
      user: String,
      path: String,
      query: String
  ): RIO[Scope, String] = {
    def ask(token: String, nonce: Option[String]) = for {
      proof <- server.newProof(
                 token,
                 nonce,
                 _ ++ Map("htm" -> "\"GET\"", "htu" -> s"\"https://api.example/v1$path\"")
               )
      socket <- ZIO.fromAutoCloseable(ZIO.attemptBlocking(Socket()))
      head   <- ZIO.attemptBlocking {
                socket.setReceiveBufferSize(4096)
                socket.setSoTimeout(20000)
                socket.connect(InetSocketAddress("127.0.0.1", server.port), 5000)
                val request =
                  s"GET $path?$query HTTP/1.1\r\nHost: x\r\nAuthorization: DPoP $token\r\nDPoP: $proof\r\n\r\n"
                Option(socket.getOutputStream).foreach(_.write(request.getBytes(US_ASCII)))
                val in   = Option(socket.getInputStream).get
                val head = StringBuilder()
                while (!head.endsWith("\r\n\r\n")) {
                  val byte = in.read()
                  if (byte < 0) throw IllegalStateException("The connection was closed")
                  head.append(byte.toChar)
                }
                head.toString.linesIterator.toList
              }
    } yield head
    for {
      token <- server.newToken(_ ++ Map("scope" -> s"\"$Scopes\"", "sub" -> s"\"$user\""))
      first <- ask(token, None)
      nonce  = first.collectFirst {
                case s"$name: $value" if name.equalsIgnoreCase("dpop-nonce") => value
              }
      head <- ask(token, nonce)
    } yield head.headOption.getOrElse("")
  }

  private def id(reply: Reply): String =
    "\"id\":\"([^\"]+)\"".r
      .findFirstMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))
      .getOrElse("")

  private def wallet(name: String) = s"""{"name":"$name","kind":"checking","currency":"USD"}"""

  private def spent(wallet: String, more: String = "") =
    s"""{"walletId":"$wallet","kind":"expense","amountMinor":1,"date":"2026-01-01","title":"T"$more}"""

  private val requests = suite("requests at once")(
    test("one user cannot take the places of the others, and gets their own back") {
      for {
        database <- TestDatabase.scoped()
        server   <- TestApiServer.start(
                    Some(database),
                    UsageConfig(RequestLimit(2), StorageUnits(50000L), RequestLimit(50))
                  )
        (eve, anna) = (User(server, "eve"), User(server, "anna"))
        _          <- eve("GET", "/budget/wallets")
        _          <- anna("GET", "/budget/wallets")
        locked     <- Promise.make[Nothing, Unit]
        finish     <- Promise.make[Nothing, Unit]
        // The writes of Eve wait for this lock
        lock <- database.transact {
                  val _ = sql"LOCK TABLE budget.tags IN EXCLUSIVE MODE".update.run()
                  Unsafe.unsafe { implicit unsafe =>
                    val _ = Runtime.default.unsafe.run(locked.succeed(()) *> finish.await)
                  }
                }.fork
        _      <- locked.await
        first  <- eve("POST", "/budget/tags", """{"name":"a"}""").fork
        second <- eve("POST", "/budget/tags", """{"name":"b"}""").fork
        // Until both wait
        _ <- database
               .transact(
                 sql"SELECT count(*) FROM pg_locks WHERE relation = 'budget.tags'::regclass AND NOT granted"
                   .query[Long]
                   .run()
                   .head
               )
               .repeatUntil(_ == 2L)
        third <- eve("GET", "/budget/wallets")
        other <- anna("GET", "/budget/wallets")
        _     <- finish.succeed(())
        _     <- lock.join
        done  <- first.join.zip(second.join)
        after <- eve("GET", "/budget/wallets")
      } yield assertTrue(
        third.status == 503,
        third.headers.get("retry-after").contains("1"),
        other.status == 200,
        (done._1.status, done._2.status) == (201, 201),
        after.status == 200
      )
    },
    test("all users together cannot load too much at once, and small requests still work") {
      for {
        database <- TestDatabase.scoped()
        server   <- TestApiServer.start(
                    Some(database),
                    UsageConfig(RequestLimit(50), StorageUnits(50000L), RequestLimit(2))
                  )
        (eve, anna) = (User(server, "eve"), User(server, "anna"))
        _          <- eve("GET", "/budget/wallets")
        _          <- anna("GET", "/budget/wallets")
        locked     <- Promise.make[Nothing, Unit]
        finish     <- Promise.make[Nothing, Unit]
        // The reports wait for this lock
        lock <- database.transact {
                  val _ = sql"LOCK TABLE portfolio.fx_rates IN ACCESS EXCLUSIVE MODE".update.run()
                  Unsafe.unsafe { implicit unsafe =>
                    val _ = Runtime.default.unsafe.run(locked.succeed(()) *> finish.await)
                  }
                }.fork
        _      <- locked.await
        first  <- eve("GET", "/portfolio/holdings").fork
        second <- eve("GET", "/portfolio/history").fork
        // Until both wait
        _ <-
          database
            .transact(
              sql"SELECT count(*) FROM pg_locks WHERE relation = 'portfolio.fx_rates'::regclass AND NOT granted"
                .query[Long]
                .run()
                .head
            )
            .repeatUntil(_ == 2L)
        heavy <- ZIO.foreach(
                   List(
                     "/portfolio/net-worth",
                     "/portfolio/net-worth/history",
                     "/portfolio/performance",
                     "/portfolio/goals",
                     "/portfolio/limits",
                     "/budget/export",
                     "/budget/transfers/suggestions",
                     "/budget/insights/unbudgeted/transactions"
                   )
                 )(anna("GET", _))
        small <-
          ZIO.foreach(List("/budget/wallets", "/budget/transactions", "/portfolio/activities"))(
            anna("GET", _)
          )
        _     <- finish.succeed(())
        _     <- lock.join
        done  <- first.join.zip(second.join)
        after <- anna("GET", "/portfolio/net-worth")
      } yield assertTrue(
        heavy.map(_.status).distinct == List(503),
        heavy.forall(_.headers.contains("retry-after")),
        small.map(_.status).distinct == List(200),
        (done._1.status, done._2.status) == (200, 200),
        after.status == 200
      )
    },
    test("one user cannot collect large answers without reading them") {
      for {
        database <- TestDatabase.scoped()
        server   <- TestApiServer.start(
                    Some(database),
                    UsageConfig(RequestLimit(1), StorageUnits(50000L), RequestLimit(50))
                  )
        (eve, anna) = (User(server, "eve"), User(server, "anna"))
        main       <- eve("POST", "/budget/wallets", wallet("W")).map(id)
        // About 11 MB, more than the network holds by itself, and just less than an export may have
        _ <- database.transact {
               val _ =
                 sql"""INSERT INTO budget.transactions
                         (id, owner_id, wallet_id, kind, amount_minor, tx_date, title, note, created_by)
                       SELECT gen_random_uuid(), 'eve', $main::uuid, 'expense', 1, date '2026-01-01', repeat('t', 200),
                              repeat('n', 400), 'eve' FROM generate_series(1, 17000)""".update.run()
             }
        hangUp <- Scope.make
        status <-
          hangUp.extend(stalled(server, "eve", "/budget/export", "from=2026-01-01&to=2026-01-01"))
        refused <- eve("GET", "/budget/wallets")
        other   <- anna("GET", "/budget/wallets")
        _       <- hangUp.close(Exit.unit)
        // The server hears of it a moment later
        after <- eve("GET", "/budget/wallets").repeatUntil(_.status == 200)
      } yield assertTrue(
        status.contains("200"),
        refused.status == 503,
        other.status == 200,
        after.status == 200
      )
    },
    test("making the same thing twice at the same moment is a conflict, and no mistake of ours") {
      for {
        server <- TestApiServer.start()
        eve     = User(server, "eve")
        found  <- ZIO.foreach(
                   List(
                     "/budget/tags"       -> """{"name":"T"}""",
                     "/budget/categories" -> """{"name":"C","kind":"expense"}""",
                     "/budget/payees"     -> """{"name":"P"}"""
                   )
                 )((path, body) => ZIO.foreachPar(1 to 20)(_ => eve("POST", path, body)))
        listed <-
          ZIO.foreach(List("tags", "categories", "payees"))(name => eve("GET", s"/budget/$name"))
      } yield assertTrue(
        found.forall(_.exists(_.status == 201)),
        found.flatten.forall(reply => Set(201, 400, 409)(reply.status)),
        listed.forall(reply => "\"id\"".r.findAllIn(reply.body).size == 1)
      )
    }
  )

  private val storage = suite("storage")(
    test("a user who stored too much can still read and delete, and then goes on") {
      for {
        // One wallet is 100, each of the 20 categories that come with it 10, and a transaction 1
        server <- TestApiServer.start(usage =
                    UsageConfig(RequestLimit(50), StorageUnits(302L), RequestLimit(50))
                  )
        eve     = User(server, "eve")
        main   <- eve("POST", "/budget/wallets", wallet("W")).map(id)
        one    <- eve("POST", "/budget/transactions", spent(main))
        two    <- eve("POST", "/budget/transactions", spent(main))
        writes <- ZIO.foreach(
                    List(
                      ("POST", "/budget/transactions", spent(main)),
                      ("PUT", s"/budget/transactions/${id(one)}", spent(main)),
                      (
                        "POST",
                        s"/budget/wallets/$main/import",
                        "date,title,amount\n2026-01-03,S,-5"
                      ),
                      (
                        "POST",
                        "/portfolio/accounts",
                        """{"name":"A","kind":"brokerage","currency":"USD"}"""
                      )
                    )
                  )((method, path, body) => eve(method, path, body))
        read    <- eve("GET", "/budget/transactions")
        other   <- User(server, "anna")("POST", "/budget/wallets", wallet("W"))
        deleted <- eve("DELETE", s"/budget/transactions/${id(one)}")
        trashed <- eve("POST", "/budget/transactions", spent(main))
        emptied <- eve("DELETE", "/budget/trash")
        again   <- eve("POST", "/budget/transactions", spent(main))
      } yield assertTrue(
        (one.status, two.status) == (201, 201),
        writes.map(_.status).distinct == List(409),
        read.status == 200,
        other.status == 201,
        deleted.status == 204,
        trashed.status == 409, // the trash counts too
        emptied.status == 200,
        again.status == 201
      )
    },
    test("one user cannot fill the catalogue of assets that all users share") {
      val limit                         = MarketRepository.MaxAssetsPerUser
      def file(prefix: String, to: Int) =
        ("date,type,symbol,quantity,price,currency" ::
          (1 to to).map(n => s"2026-01-01,buy,$prefix$n,1,1,USD").toList).mkString("\n")
      for {
        server <- TestApiServer.start()
        eve     = User(server, "eve")
        account = """{"name":"A","kind":"brokerage","currency":"USD"}"""
        mine   <- eve("POST", "/portfolio/accounts", account).map(id)
        add     = (user: User, account: String, csv: String) =>
                user("POST", s"/portfolio/accounts/$account/import", csv)
        // The last line sells what is not there, so nothing of this file may stay
        refused <- add(eve, mine, file("BAD", 5) + "\n2026-01-02,sell,BAD1,9,1,USD")
        none    <- eve("GET", "/portfolio/assets")
        full    <- add(eve, mine, file("A", limit))
        more    <- add(eve, mine, file("B", 1))
        single  <-
          eve(
            "POST",
            "/portfolio/assets",
            """{"symbol":"C","name":"C","kind":"equity","currency":"USD"}"""
          )
        anna   = User(server, "anna")
        hers  <- anna("POST", "/portfolio/accounts", account).map(id)
        other <- add(anna, hers, file("D", 1))
      } yield assertTrue(
        refused.status == 409,
        full.status == 200,
        (more.status, single.status) == (409, 409),
        other.status == 200
      ) && assertTrue(none.body == "[]")
    },
    test("the limit on assets also holds for files sent at the same moment") {
      def file(prefix: String) =
        ("date,type,symbol,quantity,price,currency" ::
          (1 to 300).map(n => s"2026-01-01,buy,$prefix$n,1,1,USD").toList).mkString("\n")
      for {
        server <- TestApiServer.start()
        eve     = User(server, "eve")
        mine   <- ZIO.foreach(List("A", "B", "C", "D"))(name =>
                  eve(
                    "POST",
                    "/portfolio/accounts",
                    s"""{"name":"$name","kind":"brokerage","currency":"USD"}"""
                  ).map(reply => name -> id(reply))
                )
        sent <- ZIO.foreachPar(mine)((name, account) =>
                  eve("POST", s"/portfolio/accounts/$account/import", file(name))
                )
      } yield assertTrue(sent.map(_.status).sorted == List(200, 409, 409, 409))
    }
  )

  private val sharing = suite("sharing")(
    test("nobody can fill the invitations of a stranger") {
      def offer(user: User, wallet: String, to: String) =
        user("POST", s"/budget/wallets/$wallet/shares", s"""{"userId":"$to"}""").map(_.status)
      for {
        server     <- TestApiServer.start()
        (eve, ben)  = (User(server, "eve"), User(server, "ben"))
        anna        = User(server, "anna")
        wallets    <- ZIO.foreach(1 to 8)(n => eve("POST", "/budget/wallets", wallet(s"W$n")).map(id))
        offered    <- ZIO.foreachPar(wallets)(offer(eve, _, "anna"))
        again      <- ZIO.foreach(wallets)(offer(eve, _, "anna"))
        joint      <- ben("POST", "/budget/wallets", wallet("Joint")).map(id)
        real       <- offer(ben, joint, "anna")
        seen       <- anna("GET", "/budget/invitations")
        everybody  <- ZIO.foreach(1 to 21)(n => offer(ben, joint, s"user$n"))
        _          <- anna("POST", s"/budget/invitations/$joint/accept")
        afterwards <- offer(ben, joint, "late")
      } yield assertTrue(
        offered.count(_ == 204) == 5,
        offered.count(_ == 409) == 3,
        again.count(_ == 204) == 5, // the ones that are there already
        real == 204,
        seen.body.contains(joint),
        everybody.count(_ == 204) == 19,
        afterwards == 409
      )
    },
    test("a member sees of a transfer only what is about the shared wallet") {
      val year = "from=2026-01-01&to=2026-12-31"
      for {
        server     <- TestApiServer.start()
        (eve, anna) = (User(server, "eve"), User(server, "anna"))
        hidden     <- eve("POST", "/budget/wallets", wallet("Hidden")).map(id)
        joint      <- eve("POST", "/budget/wallets", wallet("Joint")).map(id)
        tag        <- eve("POST", "/budget/tags", """{"name":"SECRET"}""").map(id)
        _          <- eve("POST", s"/budget/wallets/$joint/shares", """{"userId":"anna"}""")
        _          <- anna("POST", s"/budget/invitations/$joint/accept")
        secret      = s""","note":"SECRET","tags":["$tag"]"""
        in          =
          s"""{"walletId":"$hidden","toWalletId":"$joint","kind":"transfer","amountMinor":7,"date":"2026-01-01","title":"Top-up"$secret}"""
        _        <- eve("POST", "/budget/transactions", in)
        _        <- eve("POST", "/budget/transactions", spent(hidden, secret))
        _        <- eve("POST", "/budget/transactions", spent(joint, ""","note":"Shared""""))
        list     <- anna("GET", s"/budget/transactions?$year")
        searched <- anna("GET", s"/budget/transactions?$year&q=secret")
        tagged   <- anna("GET", s"/budget/transactions?$year&tag=$tag")
        csv      <- anna("GET", s"/budget/export?$year")
        own      <- eve("GET", s"/budget/transactions?$year&wallet=$joint")
      } yield assertTrue(
        List(list, csv).forall(reply =>
          reply.status == 200 && reply.body.contains("Top-up") &&
            reply.body.contains("Shared") && !reply.body.contains("SECRET")
        ),
        !list.body.contains(tag),
        !csv.body.contains("Hidden"),
        searched.body == "[]",
        tagged.body == "[]",
        own.body.contains("SECRET") // the owner still sees everything, also of one wallet
      )
    },
    test("wallets that others share cannot make an export larger than the limit") {
      def fill(user: String, wallet: String, day: String, count: Int, note: Int) =
        sql"""INSERT INTO budget.transactions
                (id, owner_id, wallet_id, kind, amount_minor, tx_date, title, note, created_by)
              SELECT gen_random_uuid(), $user, $wallet::uuid, 'expense', 100, $day::date, 'T',
                     nullif(repeat('n', $note), ''), $user FROM generate_series(1, $count)"""
      def exported(user: User, from: String, to: String) =
        user("GET", s"/budget/export?from=$from&to=$to")
      for {
        database   <- TestDatabase.scoped()
        server     <- TestApiServer.start(Some(database))
        (eve, anna) = (User(server, "eve"), User(server, "anna"))
        joint      <- eve("POST", "/budget/wallets", wallet("Joint")).map(id)
        mine       <- anna("POST", "/budget/wallets", wallet("Mine")).map(id)
        _          <- eve("POST", s"/budget/wallets/$joint/shares", """{"userId":"anna"}""")
        _          <- anna("POST", s"/budget/invitations/$joint/accept")
        _          <- database.transact {
               val _ = fill("anna", mine, "2026-01-01", 15000, 0).update.run()
               val _ = fill("eve", joint, "2026-01-02", 10000, 0).update.run()
               val _ = fill("eve", joint, "2026-01-03", 1, 0).update.run()
               // Few, but with 8 kB each
               val _ = fill("eve", joint, "2026-02-01", 3000, 8000).update.run()
               // Few, but with 100 splits each
               val _ = fill("eve", joint, "2026-03-01", 300, 0).update.run()
               val _ =
                 sql"""INSERT INTO budget.transaction_splits (transaction_id, position, category_id, amount_minor)
                       SELECT t.id, n, (SELECT id FROM budget.categories WHERE owner_id = 'eve' LIMIT 1), 1
                       FROM budget.transactions t, generate_series(1, 100) n
                       WHERE t.tx_date = '2026-03-01'""".update.run()
             }
        full   <- exported(anna, "2026-01-01", "2026-01-02")
        more   <- exported(anna, "2026-01-01", "2026-01-03")
        notes  <- exported(anna, "2026-02-01", "2026-02-01")
        splits <- exported(anna, "2026-03-01", "2026-03-01")
        owner  <- exported(eve, "2026-01-01", "2026-01-03")
      } yield assertTrue(
        full.status == 200,
        full.body.linesIterator.size == 25001, // with the header
        List(more, notes, splits).map(_.status) == List(400, 400, 400),
        List(more, notes, splits).forall(_.body.contains("shorter period")),
        owner.status == 200
      )
    },
    test("an export names only the categories, payees and tags that its transactions have") {
      for {
        server     <- TestApiServer.start()
        (eve, anna) = (User(server, "eve"), User(server, "anna"))
        joint      <- eve("POST", "/budget/wallets", wallet("Joint")).map(id)
        _          <- eve("POST", s"/budget/wallets/$joint/shares", """{"userId":"anna"}""")
        _          <- anna("POST", s"/budget/invitations/$joint/accept")
        category   <-
          eve("POST", "/budget/categories", """{"name":"Trips","kind":"expense"}""").map(id)
        payee <- eve("POST", "/budget/payees", """{"name":"Railway"}""").map(id)
        tag   <- eve("POST", "/budget/tags", """{"name":"summer"}""").map(id)
        _     <- eve("POST", "/budget/tags", """{"name":"unused"}""")
        _     <- eve(
               "POST",
               "/budget/transactions",
               spent(joint, s""","categoryId":"$category","payeeId":"$payee","tags":["$tag"]""")
             )
        csv <- anna("GET", "/budget/export?from=2026-01-01&to=2026-01-01")
      } yield assertTrue(
        csv.body.linesIterator.toList.drop(1) ==
          List("2026-01-01,expense,Joint,0.01,USD,Trips,Railway,T,,summer")
      )
    },
    test("spending cannot be taken out of a budget of somebody else") {
      val plan =
        """{"name":"B","amountMinor":100,"currency":"USD","recurrence":"monthly","startDate":"2026-01-01"}"""
      for {
        server     <- TestApiServer.start()
        (eve, anna) = (User(server, "eve"), User(server, "anna"))
        joint      <- eve("POST", "/budget/wallets", wallet("Joint")).map(id)
        hers       <- anna("POST", "/budget/budgets", plan).map(id)
        own        <- eve("POST", "/budget/budgets", plan).map(id)
        without     = (budget: String) => spent(joint, s""","excludedBudgets":["$budget"]""")
        refused    <- eve("POST", "/budget/transactions", without(hers))
        accepted   <- eve("POST", "/budget/transactions", without(own))
        changed    <- eve("PUT", s"/budget/transactions/${id(accepted)}", without(hers))
        _          <- eve("DELETE", s"/budget/budgets/$own")
        // An app that sends back what it read still works after the budget is gone
        kept <- eve("PUT", s"/budget/transactions/${id(accepted)}", without(own))
      } yield assertTrue(
        hers.nonEmpty,
        (refused.status, accepted.status, changed.status, kept.status) == (404, 201, 404, 200)
      )
    }
  )

  def spec = suite("UsageLimitAttackSpec")(requests, storage, sharing) @@
    TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.timeout(1.minute)

}
