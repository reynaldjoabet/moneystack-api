package moneystack.http

import java.time.LocalDate

import zio.*
import zio.json.{DecoderOps, EncoderOps}
import zio.json.ast.Json
import zio.test.*

import moneystack.client.banks.{AccountStatement, BankStatements}
import moneystack.client.banks.BankClient.Failure
import moneystack.config.{BankTokenKey, UsageConfig}
import moneystack.job.BankTokenRotationJob
import moneystack.model.budget.*
import moneystack.model.StorageUnits
import moneystack.repository.{UsageRepository, UserDatabase}
import moneystack.repository.budget.BankConnectionRepository
import moneystack.repository.codecs.bytes
import moneystack.service.budget.{BankSetupService, BankSyncService, BankTokenCipher, MoneyService}
import moneystack.testkit.{TestApiServer, TestBankAccess, TestJobDatabase, TestUser}
import moneystack.FeatureLayers
import resourceserver.testkit.{TestDatabase, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply
import com.augustnagro.magnum.*

/**
  * Bank connections, from the token that a user enters to the transactions in the budget account.
  * The server itself loads nothing here: each round is started by the test.
  */
object BankConnectionSpec extends ZIOSpecDefault {

  private def ids(reply: Reply): List[String] =
    """"id":"([^"]+)"""".r
      .findAllMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))
      .toList

  private def id(reply: Reply): String = ids(reply).headOption.getOrElse("")

  private def accountId(reply: Reply, name: String): String =
    s""""id":"([^"]+)","bankConnectionId":"[^"]+","name":"$name"""".r
      .findFirstMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))
      .getOrElse("")

  private def field(reply: Reply, name: String): Option[String] =
    s""""$name":"([^"]+)"""".r
      .findFirstMatchIn(reply.body)
      .flatMap(found => Option(found.group(1)))

  private final case class Fixture(
      database: TestDatabase,
      server: TestResourceServer,
      banks: TestBankAccess,
      service: BankSyncService,
      worker: UserDatabase,
      moneyService: MoneyService
  ) {

    val anna: TestUser = user("anna")

    def user(name: String): TestUser =
      TestUser(server, name, "budget:read budget:write notifications:read")

    def execute(statement: String): UIO[Unit] =
      database.transact { val _ = Frag(statement, Nil, FragWriter.empty).update.run() }

    def number(query: String): UIO[Long] =
      database.transact(Frag(query, Nil, FragWriter.empty).query[Long].run().sum)

    def budgetAccount(currency: String = "USD", user: TestUser = anna): Task[String] =
      user(
        "POST",
        "/budget/accounts",
        s"""{"name":"A","kind":"checking","currency":"$currency"}"""
      ).map(id)

    def request(token: String): Task[Reply] =
      anna("POST", "/budget/bank-connections", s"""{"provider":"simplefin","token":"$token"}""")

    /**
      * As the list shows the connection when the worker has connected it.
      */
    def connect(token: String = "secret-token"): Task[Reply] =
      for {
        requested <- request(token)
        _         <- setup
        listed    <- list
      } yield listed.copy(body = connectionOf(listed, id(requested)))

    val setup: UIO[Unit] = banks.setup(worker)

    /**
      * As if the time had come to try the provider again.
      */
    val retrySetup: UIO[Unit] =
      execute(
        "UPDATE budget.bank_connections SET setup_at = now() - interval '1 second' WHERE setup_at IS NOT NULL"
      ) *>
        ZIO
          .scoped(
            BankSetupService
              .scoped(BankConnectionRepository(worker), banks.bankAccess)
              .flatMap(_.setupDue)
          )
          .unit

    def link(
        connected: Reply,
        name: String,
        budgetAccount: String,
        more: String = ""
    ): Task[Reply] =
      anna(
        "PUT",
        s"/budget/bank-connections/${id(connected)}/accounts/${accountId(connected, name)}",
        s"""{"budgetAccountId":"$budgetAccount"$more}"""
      )

    /**
      * As if its time had come.
      */
    val sync: UIO[Int] =
      execute("UPDATE budget.bank_connections SET next_sync_at = now() - interval '1 second'") *>
        service.syncDue

    val list: Task[Reply] = anna("GET", "/budget/bank-connections")

    val transactions: Task[Reply] = anna(
      "GET",
      "/budget/transactions?from=2020-01-01&to=2100-12-31"
    )

    def titles: Task[List[String]] = transactions.map(reply =>
      """"title":"([^"]+)"""".r
        .findAllMatchIn(reply.body)
        .flatMap(found => Option(found.group(1)))
        .toList
        .sorted
    )

    def withLimit(maxStored: StorageUnits): BankSyncService =
      serviceOf(worker, moneyService, banks, TestApiServer.Usage.copy(maxStored = maxStored))

  }

  /**
    * The part of a list about one connection.
    */
  private def connectionOf(listed: Reply, bankConnectionId: String): String =
    listed.body
      .fromJson[List[Json]]
      .getOrElse(Nil)
      .map(_.toJson)
      .find(_.contains(s""""id":"$bankConnectionId""""))
      .getOrElse("")

  private def serviceOf(
      worker: UserDatabase,
      moneyService: MoneyService,
      banks: TestBankAccess,
      usageConfig: UsageConfig
  ) =
    BankSyncService(
      BankConnectionRepository(worker),
      moneyService,
      UsageRepository(worker),
      usageConfig,
      banks.bankAccess
    )

  private val fixture =
    for {
      database <- TestDatabase.scoped()
      banks    <- TestBankAccess.make
      server   <- TestApiServer.start(Some(database), bankTokenCipher = Some(TestBankAccess.cipher))
      worker   <- TestJobDatabase.on(database, "_bank_sync").flatMap(UserDatabase.make)
      money    <- FeatureLayers.budgetServices.build
                 .provideSomeEnvironment[Scope](_.add(worker))
                 .map(_.get[MoneyService])
    } yield Fixture(
      database,
      server,
      banks,
      serviceOf(worker, money, banks, TestApiServer.Usage),
      worker,
      money
    )

  private val today = Clock.instant.map(now => LocalDate.ofInstant(now, java.time.ZoneOffset.UTC))

  private def transaction(
      id: String,
      date: LocalDate,
      amount: String = "-12.34",
      merchant: Option[String] = None
  ) =
    ProviderTransaction(
      ProviderTransactionId.assume(id),
      date,
      BigDecimal(amount),
      s"Title $id",
      merchant
    )

  private val connections = suite("connections")(
    test("the token is stored encrypted, is in no answer, and only its owner sees the connection") {
      for {
        found     <- fixture
        requested <- found.request("secret-token")
        waiting   <- found.list
        _         <- found.setup
        listed    <- found.list
        others    <- found.user("ben")("GET", "/budget/bank-connections")
        rows      <-
          found.database.transact(
            sql"""SELECT c::text || convert_from(decode(replace(encode(encrypted_tokens, 'hex'), '00', '01'), 'hex'), 'LATIN1')
                      FROM budget.bank_connections c""".query[String].run().toList
          )
        stored <- found.database.transact(
                    sql"SELECT id, encrypted_tokens FROM budget.bank_connections"
                      .query[(java.util.UUID, Array[Byte])]
                      .run()
                      .toList
                  )
        kept = stored.flatMap((id, bytes) =>
                 TestBankAccess.cipher.decrypt(BankConnectionId(id), bytes).map(_.token)
               )
      } yield assertTrue(
        requested.status == 202,
        field(requested, "status").contains("connecting"),
        // Nothing but the connection itself
        ids(waiting) == ids(requested),
        ids(listed).size == 4,
        field(listed, "status").contains("ready"),
        listed.body.contains("My Bank"),
        listed.body.contains(""""balanceMinor":12345"""),
        others.body == "[]",
        !(requested.body + listed.body + rows.mkString).contains("secret-token"),
        kept == List("kept-secret-token")
      )
    },
    test("refuses an app token that doesn't belong, and more than 10 connections") {
      for {
        found <- fixture
        extra <- found.anna(
                   "POST",
                   "/budget/bank-connections",
                   """{"provider":"monobank","token":"secret-token","appToken":"b"}"""
                 )
        missing <- found.anna(
                     "POST",
                     "/budget/bank-connections",
                     """{"provider":"akahu","token":"secret-token"}"""
                   )
        header <- found.request("""a\r\nX-Other: b""")
        none   <- found.list
        many   <- ZIO.foreachPar((1 to 14).toList)(_ => found.request("secret-token"))
        count  <- found.number("SELECT count(*) FROM budget.bank_connections")
      } yield assertTrue(
        List(extra, missing, header).map(_.status) == List(400, 400, 400),
        !List(extra, missing, header).exists(_.body.contains("secret-token")),
        none.body == "[]",
        many.map(_.status).toSet == Set(202, 409),
        count == 10L
      )
    },
    test("tokens that the provider refuses are not shown to it again, and the user is told") {
      for {
        found         <- fixture
        requested     <- found.request("wrong")
        _             <- found.setup
        refused       <- found.list
        notifications <- found.anna("GET", "/notifications")
        refresh       <- found.anna("POST", s"/budget/bank-connections/${id(requested)}/refresh")
        _             <- found.retrySetup
        claims        <- found.banks.claimed
      } yield assertTrue(
        requested.status == 202,
        field(refused, "problem").contains("tokens_refused"),
        field(refused, "status").contains("ready"),
        ids(notifications).size == 1,
        refresh.status == 409,
        claims == List("wrong")
      )
    },
    test("a provider that can't say the accounts yet keeps the connection, and is asked again") {
      for {
        found     <- fixture
        _         <- found.banks.accountsFail(true)
        requested <- found.request("once")
        _         <- found.setup
        without   <- found.list
        _         <- found.banks.accountsFail(false)
        _         <- found.retrySetup
        complete  <- found.list
        claims    <- found.banks.claimed
      } yield assertTrue(
        ids(without) == ids(requested),
        field(without, "status").contains("loading_accounts"),
        ids(complete).size == 4,
        field(complete, "status").contains("ready"),
        // A token that works once is only shown once
        claims == List("once")
      )
    },
    test("a provider that can't be reached is asked again with the same tokens") {
      for {
        found   <- fixture
        _       <- found.request("away")
        _       <- found.setup
        waiting <- found.list
        _       <- found.retrySetup
        claims  <- found.banks.claimed
        wait    <-
          found.number(
            "SELECT extract(epoch FROM setup_at - now())::int8 FROM budget.bank_connections"
          )
      } yield assertTrue(
        field(waiting, "status").contains("connecting"),
        claims == List("away", "away"),
        // 10 seconds after the first time, a minute after the second
        wait > 30L && wait <= 60L
      )
    },
    test("a worker that stops first stores what the provider answers to a token that works once") {
      for {
        found   <- fixture
        started <- Promise.make[Nothing, Unit]
        goOn    <- Promise.make[Nothing, Unit]
        _       <- found.request("slow")
        _       <- found.banks.holdClaims(started.succeed(()) *> goOn.await)
        worker  <- found.setup.fork
        _       <- started.await
        stopped <- worker.interrupt.fork
        early   <- stopped.poll.delay(200.millis)
        _       <- goOn.succeed(())
        _       <- stopped.join
        stored  <-
          found.database.transact(
            sql"SELECT id, encrypted_tokens FROM budget.bank_connections WHERE waiting_tokens IS NULL"
              .query[(java.util.UUID, Array[Byte])]
              .run()
              .toList
          )
        kept = stored.flatMap((id, bytes) =>
                 TestBankAccess.cipher.decrypt(BankConnectionId(id), bytes).map(_.token)
               )
      } yield assertTrue(early.isEmpty, kept == List("kept-slow"))
    },
    test("what the provider answers to old tokens doesn't replace the new ones of the user") {
      for {
        found     <- fixture
        requested <- found.request("old")
        _         <- found.banks.holdClaims(
               found
                 .anna(
                   "PUT",
                   s"/budget/bank-connections/${id(requested)}/tokens",
                   """{"token":"new"}"""
                 )
                 .orDie *> found.banks.holdClaims(ZIO.unit)
             )
        _      <- found.setup
        stored <- found.database.transact(
                    sql"SELECT id, encrypted_tokens FROM budget.bank_connections"
                      .query[(java.util.UUID, Array[Byte])]
                      .run()
                      .toList
                  )
        kept = stored.flatMap((id, bytes) =>
                 TestBankAccess.cipher.decrypt(BankConnectionId(id), bytes).map(_.token)
               )
        claims <- found.banks.claimed
      } yield assertTrue(claims == List("old", "new"), kept == List("kept-new"))
    },
    test("several workers show a token to the provider only once") {
      for {
        found  <- fixture
        _      <- found.request("once")
        _      <- ZIO.foreachParDiscard(1 to 6)(_ => found.setup)
        claims <- found.banks.claimed
      } yield assertTrue(claims == List("once"))
    },
    test("without a key for the tokens nobody can connect a bank") {
      for {
        database <- TestDatabase.scoped()
        server   <- TestApiServer.start(Some(database))
        anna      = TestUser(server, "anna", "budget:read budget:write")
        refused  <-
          anna("POST", "/budget/bank-connections", """{"provider":"simplefin","token":"a"}""")
        listed <- anna("GET", "/budget/bank-connections")
      } yield assertTrue(refused.status == 409, listed.status == 200)
    },
    test("a bank account goes only into one's own budget account in the same currency") {
      for {
        found     <- fixture
        connected <- found.connect()
        dollars   <- found.budgetAccount()
        bens      <- found.budgetAccount(user = found.user("ben"))
        other     <- found.link(connected, "Euro", dollars)
        notOwn    <- found.link(connected, "Checking", bens)
        linked    <- found.link(connected, "Checking", dollars, ""","since":"2020-01-01"""")
        day       <- today
      } yield assertTrue(
        other.status == 400,
        notOwn.status == 404,
        linked.status == 200,
        // Two years at most
        field(linked, "since").contains(day.minusDays(730).toString)
      )
    },
    test(
      "a deleted connection leaves its transactions, and a second sync within minutes is refused"
    ) {
      for {
        found     <- fixture
        day       <- today
        _         <- found.banks.answerWith(TestBankAccess.all(transaction("1", day)))
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        path       = s"/budget/bank-connections/${id(connected)}"
        first     <- found.anna("POST", s"$path/sync")
        _         <- found.sync
        again     <- found.anna("POST", s"$path/sync")
        deleted   <- found.anna("DELETE", path)
        gone      <- found.anna("POST", s"$path/sync")
        titles    <- found.titles
        rest      <-
          found.number(
            "SELECT (SELECT count(*) FROM budget.connected_bank_accounts) + (SELECT count(*) FROM budget.loaded_bank_transactions)"
          )
      } yield assertTrue(
        List(first, again, deleted, gone).map(_.status) == List(204, 409, 204, 404),
        titles == List("Title 1"),
        rest == 0L
      )
    }
  )

  private val rounds = suite("rounds")(
    test("transactions arrive once, for review, and one that was deleted stays away") {
      for {
        found     <- fixture
        day       <- today
        _         <- found.anna("POST", "/budget/payees", """{"name":"Shop"}""")
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        _         <- found.banks.answerWith(
               TestBankAccess.all(
                 transaction("1", day, merchant = Some("Shop")),
                 transaction("2", day, "50"),
                 transaction("2", day, "50"),
                 transaction("nothing", day, "0"),
                 transaction("old", day.minusDays(400))
               )
             )
        count  <- found.sync
        loaded <- found.transactions
        payees <-
          found.number("SELECT count(*) FROM budget.transactions WHERE payee_id IS NOT NULL")
        imports  <- found.anna("GET", "/budget/imports")
        _        <- found.anna("DELETE", s"/budget/transactions/${id(loaded)}")
        _        <- found.sync
        after    <- found.titles
        nobody   <- found.service.syncDue
        reviewed <- found.number("SELECT count(*) FROM budget.transactions WHERE NOT needs_review")
        listed   <- found.list
      } yield assertTrue(
        count == 1,
        loaded.body.contains(""""amountMinor":1234"""),
        loaded.body.contains(""""amountMinor":5000"""),
        ids(loaded).distinct.size == 2,
        ids(imports).size == 1,
        after.size == 1,
        nobody == 0,
        payees == 1L,
        reviewed == 0L,
        field(listed, "syncedAt").isDefined
      )
    },
    test("what an import added can be undone, and does not come back by itself") {
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        _         <- found.banks.answerWith(TestBankAccess.all(transaction("1", day)))
        _         <- found.sync
        imports   <- found.anna("GET", "/budget/imports")
        undone    <- found.anna("DELETE", s"/budget/imports/${id(imports)}")
        _         <- found.sync
        titles    <- found.titles
      } yield assertTrue(undone.status < 300, titles.isEmpty)
    },
    test("a long time is loaded in parts, and the next round goes back 14 days") {
      for {
        found     <- fixture
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        half       = Clock.instant.map(_.minus(30.days))
        _         <- found.banks.answerWith((_, wanted, _) =>
               half.map(until =>
                 BankStatements(wanted.map(account => AccountStatement(account.id, Nil, until)))
               )
             )
        _    <- found.sync
        wait <-
          found.number(
            "SELECT extract(epoch FROM next_sync_at - now())::int8 FROM budget.bank_connections"
          )
        partly <- found.list
        _      <- found.banks.answerWith(TestBankAccess.all())
        _      <- found.sync
        pause  <-
          found.number(
            "SELECT extract(epoch FROM next_sync_at - now())::int8 FROM budget.bank_connections"
          )
        _     <- found.sync
        asked <- found.banks.asked.map(_.flatMap(_.map(_.from)))
        now   <- Clock.instant
        days   = asked.map(from => java.time.Duration.between(from, now).toHours / 24.0)
      } yield assertTrue(
        wait > 30L && wait <= 60L,
        field(partly, "syncedAt").isEmpty,
        pause > 11L * 3600,
        days.map(_.round) match {
          case List(first, second, third) =>
            (first == 181L || first == 182L) && second == 30L && third == 14L
          case _ => false
        }
      )
    },
    test("an account that always fails doesn't hold up the others") {
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        first     <- found.budgetAccount()
        second    <- found.budgetAccount()
        _         <- found.link(connected, "Checking", first)
        _         <- found.link(connected, "Savings", second)
        _         <-
          found.banks.answerWith((_, wanted, now) =>
            ZIO.succeed(
              BankStatements(
                wanted
                  .filter(_.id == ProviderAccountId("checking"))
                  .map(account =>
                    AccountStatement(
                      account.id,
                      List(transaction(now.toEpochMilli.toString, day)),
                      now
                    )
                  ),
                failedAccountIds = List(ProviderAccountId("savings")),
                bankLoginNeeded = true,
                detail = Some("Log in")
              )
            )
          )
        _             <- found.sync.repeatN(3)
        titles        <- found.titles
        asked         <- found.banks.asked.map(_.map(_.size))
        listed        <- found.list
        notifications <- found.anna("GET", "/notifications")
      } yield assertTrue(
        titles.size == 4,
        asked == List(2, 2, 2, 2),
        field(listed, "syncedAt").isEmpty,
        listed.body.contains(""""problem":"bank_login_needed","problemDetail":"Log in""""),
        ids(notifications).size == 1,
        !notifications.body.contains("Log in\"")
      )
    },
    test("an account that the provider refuses doesn't hold up the others, and stays a problem") {
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        first     <- found.budgetAccount()
        second    <- found.budgetAccount()
        // Asked for first each time, because it goes back furthest
        _ <- found.link(connected, "Checking", first, s""","since":"${day.minusDays(300)}"""")
        _ <- found.link(connected, "Savings", second)
        // One account in each request, like most providers
        _ <- found.banks.answerWith((bankTokens, wanted, now) =>
               if (wanted.headOption.exists(_.id == ProviderAccountId("checking")))
                 ZIO.fail(Failure.Refused(400))
               else TestBankAccess.all(transaction("1", day))(bankTokens, wanted.take(1), now)
             )
        _        <- found.sync.repeatN(1)
        titles   <- found.titles
        listed   <- found.list
        _        <- found.banks.answerWith(TestBankAccess.all(transaction("1", day)))
        _        <- found.sync
        repaired <- found.list
      } yield assertTrue(
        titles == List("Title 1"),
        field(listed, "problem").contains("unavailable"),
        field(listed, "syncedAt").isEmpty,
        field(repaired, "problem").isEmpty,
        field(repaired, "syncedAt").isDefined
      )
    },
    test("two bank accounts can share a budget account and the ids of their transactions") {
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        _         <- found.link(connected, "Savings", account)
        _         <- found.banks.answerWith(TestBankAccess.all(transaction("1", day)))
        _         <- found.sync
        titles    <- found.titles
      } yield assertTrue(titles == List("Title 1", "Title 1"))
    },
    test("the bank follows when its budget account is merged into another one") {
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        account   <- found.budgetAccount()
        into      <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        _         <- found.banks.answerWith(TestBankAccess.all(transaction("1", day)))
        _         <- found.sync
        merged    <- found.anna("POST", s"/budget/accounts/$account/merge", s"""{"into":"$into"}""")
        _         <-
          found.banks.answerWith(TestBankAccess.all(transaction("1", day), transaction("2", day)))
        _      <- found.sync
        titles <- found.titles
      } yield assertTrue(merged.status == 200, titles == List("Title 1", "Title 2"))
    },
    test("a user who has stored as much as they may gets no more") {
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        many       = (1 to 1200).toList.map(n => transaction(n.toString, day))
        _         <- found.banks.answerWith(TestBankAccess.all(many*))
        stored    <- UsageRepository(found.worker)
                    .storedBy(resourceserver.model.jose.Subject("anna"))
                    .map(_.value: Long)
        _      <- found.execute("UPDATE budget.bank_connections SET next_sync_at = now()")
        _      <- found.withLimit(StorageUnits.assume(stored + 600L)).syncDue
        some   <- found.number("SELECT count(*) FROM budget.transactions")
        full   <- found.list
        _      <- found.sync
        rest   <- found.number("SELECT count(*) FROM budget.transactions")
        listed <- found.list
      } yield assertTrue(
        some == 1000L,
        field(full, "problem").contains("storage_full"),
        rest == 1200L,
        field(listed, "problem").isEmpty
      )
    }
  )

  private val failures = suite("failures")(
    test("after two refusals in a row it waits for new tokens, and tells the user once") {
      for {
        found         <- fixture
        connected     <- found.connect()
        account       <- found.budgetAccount()
        _             <- found.link(connected, "Checking", account)
        _             <- found.banks.answerWith((_, _, _) => ZIO.fail(Failure.TokensRefused))
        _             <- found.sync
        once          <- found.list
        _             <- found.sync
        twice         <- found.list
        third         <- found.sync
        path           = s"/budget/bank-connections/${id(connected)}"
        notifications <- found.anna("GET", "/notifications")
        _             <- found.anna("PUT", s"$path/tokens", """{"token":"wrong"}""")
        _             <- found.setup
        wrong         <- found.list
        still         <- found.sync
        _             <- found.banks.answerWith((bankTokens, wanted, now) =>
               if (bankTokens.token == "kept-new") TestBankAccess.all()(bankTokens, wanted, now)
               else ZIO.fail(Failure.TokensRefused)
             )
        replaced <- found.anna("PUT", s"$path/tokens", """{"token":"new"}""")
        _        <- found.setup
        works    <- found.sync
        after    <- found.list
      } yield assertTrue(
        field(once, "problem").isEmpty,
        field(twice, "problem").contains("tokens_refused"),
        third == 0,
        ids(notifications).size == 1,
        field(notifications, "kind").contains("bank_connection"),
        field(wrong, "problem").contains("tokens_refused"),
        still == 0,
        replaced.status == 202,
        works == 1,
        field(after, "problem").isEmpty,
        field(after, "syncedAt").isDefined
      )
    },
    test("tokens that were copied to another connection in the database don't work there") {
      for {
        found  <- fixture
        first  <- found.connect()
        second <- found.connect("other")
        a      <- found.budgetAccount()
        _      <- found.link(second, "Checking", a)
        _      <-
          found.execute(
            s"UPDATE budget.bank_connections SET encrypted_tokens = (SELECT encrypted_tokens FROM budget.bank_connections WHERE id = '${id(first)}')"
          )
        _     <- found.sync
        asked <- found.banks.asked
      } yield assertTrue(asked.isEmpty)
    },
    test("a provider that is away is asked again later, and one that says when, not before") {
      for {
        found     <- fixture
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        wait       =
          found.number(
            "SELECT extract(epoch FROM next_sync_at - now())::int8 / 60 FROM budget.bank_connections"
          )
        _             <- found.banks.answerWith((_, _, _) => ZIO.fail(Failure.Refused(503)))
        _             <- found.sync
        usual         <- wait
        _             <- found.banks.answerWith((_, _, _) => ZIO.fail(Failure.TooManyRequests(Some(5.hours))))
        _             <- found.sync
        asWanted      <- wait
        listed        <- found.list
        notifications <- found.anna("GET", "/notifications")
      } yield assertTrue(
        usual >= 58L && usual <= 60L,
        asWanted >= 298L && asWanted <= 300L,
        field(listed, "problem").contains("unavailable"),
        ids(notifications).isEmpty
      )
    },
    test("a provider 503 outage does not mark the first account as failed") {
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        first     <- found.budgetAccount()
        second    <- found.budgetAccount()
        _         <- found.link(connected, "Checking", first)
        _         <- found.link(connected, "Savings", second)
        _         <- found.banks.answerWith((_, _, _) => ZIO.fail(Failure.Refused(503)))
        _         <- found.sync
        failed    <-
          found.number("SELECT count(*) FROM budget.connected_bank_accounts WHERE failed")
        _      <- found.banks.answerWith(TestBankAccess.all(transaction("1", day)))
        _      <- found.sync
        titles <- found.titles
      } yield assertTrue(failed == 0L, titles == List("Title 1", "Title 1"))
    },
    test(
      "tokens encrypted with a previous key are lazily re-encrypted under the active key on sync"
    ) {
      val newKey = BankTokenKey
        .either(
          java.util.Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 11 + 3).toByte))
        )
        .fold(problem => throw IllegalStateException(problem), identity)
      val oldKey = BankTokenKey
        .either(java.util.Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 7).toByte)))
        .fold(problem => throw IllegalStateException(problem), identity)
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        _         <- found.banks.answerWith(TestBankAccess.all(transaction("1", day)))
        rotating   = BankSyncService(
                     BankConnectionRepository(found.worker),
                     found.moneyService,
                     UsageRepository(found.worker),
                     TestApiServer.Usage,
                     found.banks.bankAccess.copy(cipher = BankTokenCipher(newKey, Some(oldKey)))
                   )
        _ <- found.execute(
               "UPDATE budget.bank_connections SET next_sync_at = now() - interval '1 second'"
             )
        _      <- rotating.syncDue
        stored <- found.database.transact(
                    sql"SELECT id, encrypted_tokens FROM budget.bank_connections"
                      .query[(java.util.UUID, Array[Byte])]
                      .run()
                      .head
                  )
        (connUuid, bytes) = stored
        newOnly           = BankTokenCipher(newKey)
        titles           <- found.titles
      } yield assertTrue(
        titles == List("Title 1"),
        newOnly
          .decrypt(BankConnectionId(connUuid), bytes)
          .map(_.token)
          .contains("kept-secret-token")
      )
    },
    test("local key errors remain retryable and rotation covers unlinked connections") {
      def key(multiplier: Int) = BankTokenKey
        .either(
          java.util.Base64.getEncoder.encodeToString(
            Array.tabulate(32)(n => (n * multiplier).toByte)
          )
        )
        .fold(problem => throw IllegalStateException(problem), identity)
      val newKey = key(11)
      for {
        found     <- fixture
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        repository = BankConnectionRepository(found.worker)
        wrong      = BankSyncService(
                  repository,
                  found.moneyService,
                  UsageRepository(found.worker),
                  TestApiServer.Usage,
                  found.banks.bankAccess.copy(cipher = BankTokenCipher(newKey))
                )
        _ <- ZIO.foreachDiscard(1 to 2)(_ =>
               found.execute(
                 "UPDATE budget.bank_connections SET next_sync_at = now() - interval '1 second'"
               ) *> wrong.syncDue
             )
        retryable <-
          found.number("SELECT count(*) FROM budget.bank_connections WHERE problem = 'unavailable' AND refusals = 0")
        _      <- found.connect()
        failed <- BankTokenRotationJob.rotate(repository, BankTokenCipher(newKey)).exit
        _      <- BankTokenRotationJob.rotate(repository, BankTokenCipher(newKey, Some(key(7))))
        _      <- BankTokenRotationJob.rotate(repository, BankTokenCipher(newKey))
        rows   <- repository.tokenBatch(None)
      } yield assertTrue(retryable == 1L, failed.isFailure, rows.size == 2)
    },
    test("two servers never load the same connection at the same moment") {
      for {
        found     <- fixture
        connected <- found.connect()
        account   <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        _         <- found.execute("UPDATE budget.bank_connections SET next_sync_at = now()")
        started   <- Promise.make[Nothing, Unit]
        goOn      <- Promise.make[Nothing, Unit]
        _         <- found.banks.answerWith((bankTokens, wanted, now) =>
               started.succeed(()) *> goOn.await *>
                 TestBankAccess.all()(bankTokens, wanted, now)
             )
        first  <- found.service.syncDue.fork
        _      <- started.await
        others <- ZIO.foreachPar((1 to 5).toList)(_ => found.service.syncDue)
        _      <- goOn.succeed(())
        count  <- first.join
      } yield assertTrue(count == 1, others.sum == 0)
    },
    test("what is loaded while the user chooses another budget account goes to neither") {
      for {
        found     <- fixture
        day       <- today
        connected <- found.connect()
        account   <- found.budgetAccount()
        other     <- found.budgetAccount()
        _         <- found.link(connected, "Checking", account)
        _         <- found.banks.answerWith((bankTokens, wanted, now) =>
               found.link(connected, "Checking", other).orDie *>
                 TestBankAccess.all(transaction("1", day))(bankTokens, wanted, now)
             )
        _      <- found.sync
        during <- found.titles
        _      <- found.banks.answerWith(TestBankAccess.all(transaction("1", day)))
        _      <- found.sync
        where  <-
          found.number(s"SELECT count(*) FROM budget.transactions WHERE account_id = '$other'")
        titles <- found.titles
      } yield assertTrue(during.isEmpty, where == 1L, titles == List("Title 1"))
    }
  )

  def spec =
    suite("BankConnections")(connections, rounds, failures) @@
      // One of them waits for another fiber, which could have failed
      TestAspect.timeout(1.minute) @@ TestAspect.withLiveClock

}
