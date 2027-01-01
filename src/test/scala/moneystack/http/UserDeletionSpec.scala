package moneystack.http

import zio.*
import zio.stream.ZStream
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.attachments.{AttachmentStorage, StagedUpload}
import moneystack.model.budget.AttachmentId
import moneystack.repository.{UserDatabase, UserDeletionRepository}
import moneystack.repository.budget.AttachmentRepository
import moneystack.service.budget.AttachmentService
import moneystack.service.userdata.UserDeletionService
import moneystack.testkit.{RowsOfUser, TestApiServer}
import resourceserver.infra.PostgresDatabase
import resourceserver.testkit.{TestDatabase, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply

/**
  * That nothing of a user is left, and everything of the others is.
  */
object UserDeletionSpec extends ZIOSpecDefault {

  private val Scope = "user-data:delete"

  /**
    * Only remembers which files it was told to delete.
    */
  private final class TestStorage(deleted: Ref[Set[AttachmentId]], down: Ref[Boolean])
      extends AttachmentStorage {

    def store(attachmentId: AttachmentId, upload: StagedUpload, mediaType: String): Task[Unit] =
      ZIO.unit

    def load(attachmentId: AttachmentId): Task[ZStream[Any, Throwable, Byte]] =
      ZIO.succeed(ZStream.empty)

    def delete(attachmentId: AttachmentId): Task[Unit] =
      ZIO.fail(RuntimeException("down")).whenZIO(down.get) *> deleted.update(_ + attachmentId)

    val deletedIds: UIO[Set[AttachmentId]]  = deleted.get
    def setDown(isDown: Boolean): UIO[Unit] = down.set(isDown)

  }

  private final case class Fixture(
      database: TestDatabase,
      server: TestResourceServer,
      storage: TestStorage,
      repository: UserDeletionRepository,
      userDeletionService: UserDeletionService
  ) {

    /**
      * As a user who has just logged in.
      */
    def ask(user: String, query: String = "?endSharing=true"): Task[Reply] =
      Clock.instant.flatMap(now =>
        server.call(
          "DELETE",
          s"/me/data$query",
          Scope,
          user = user,
          authTime = Some(now.minusSeconds(60))
        )
      )

    def progress(user: String): Task[Reply] =
      server.call("GET", "/me/data/deletion", Scope, user = user)

    def execute(statement: String): UIO[Unit] =
      database.transact { val _ = Frag(statement, Nil, FragWriter.empty).update.run() }

    /**
      * As the server does when the 2 minutes are over.
      */
    val run: UIO[Unit] =
      execute("UPDATE user_deletions SET next_step_at = now()") *> userDeletionService.deleteDue

    val rowsOfEachTable: UIO[Map[String, Long]] =
      database.transact {
        val tables = Frag(
          s"""SELECT c.oid::regclass::text FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
             |WHERE c.relkind = 'r' AND n.nspname IN (${RowsOfUser.Schemas
              .mkString("'", "', '", "'")})""".stripMargin,
          Nil,
          FragWriter.empty
        ).query[String].run()
        tables
          .map(table =>
            table -> Frag(s"SELECT count(*) FROM $table", Nil, FragWriter.empty)
              .query[Long]
              .run()
              .sum
          )
          .toMap
          // Proofs of the requests of this test
          .removed("used_proof")
      }

  }

  private val fixture =
    for {
      database     <- TestDatabase.scoped()
      server       <- TestApiServer.start(Some(database))
      storage      <- (Ref.make(Set.empty[AttachmentId]) <*> Ref.make(false)).map(TestStorage(_, _))
      userDatabase <-
        PostgresDatabase.scoped(database.config).flatMap(UserDatabase.make)
    } yield Fixture(
      database,
      server,
      storage,
      UserDeletionRepository(userDatabase),
      UserDeletionService(
        UserDeletionRepository(userDatabase),
        AttachmentService(AttachmentRepository(userDatabase), Some(storage))
      )
    )

  def spec = suite("Deleting all data of a user")(
    test("a replaced reservation cannot delete, postpone or finish another worker's batch") {
      for {
        found  <- fixture
        _      <- RowsOfUser("anna").insertInto(found.database)
        _      <- found.ask("anna")
        now    <- Clock.instant
        reserve = found.repository.reserve(1, now, now.plusSeconds(900)).map(_.head)
        expire  =
          found.execute("UPDATE user_deletions SET next_step_at = now() - interval '1 minute'")
        _        <- expire
        old      <- reserve
        _        <- expire
        expired  <- found.repository.deleteSome(old, 100, now)
        current  <- reserve
        before   <- found.rowsOfEachTable
        removed  <- found.repository.deleteSome(old, 100, now)
        finished <- found.repository.finish(old, now)
        _        <- found.repository.postpone(old, now.minusSeconds(1))
        after    <- found.rowsOfEachTable
        taken    <- found.repository.reserve(1, now, now.plusSeconds(900))
        progress <- found.repository.deleteSome(current, 100, now)
      } yield assertTrue(!expired, !removed, !finished, before == after, taken.isEmpty, progress)
    },
    test("accounting retries survive personal deletion and still require current membership") {
      for {
        found <- fixture
        _     <- found.execute("INSERT INTO accounting.accountant (subject) VALUES ('anna')")
        send   = found.server.call(
                 "POST",
                 "/accountant/contacts",
                 "accounting:read accounting:write",
                 """{"name":"Customer","kind":"customer"}""",
                 "anna",
                 List("Idempotency-Key" -> "\"company\"")
               )
        first  <- send
        asked  <- found.ask("anna")
        _      <- found.run
        done   <- found.progress("anna")
        replay <- send
        count  <- found.database.transact(
                   sql"SELECT count(*) FROM accounting.contacts".query[Long].run().sum
                 )
        _      <- found.execute("DELETE FROM accounting.accountant WHERE subject = 'anna'")
        denied <- send
      } yield assertTrue(
        first.status == 201,
        asked.status == 202,
        done.status == 404,
        replay.status == 201,
        replay.body == first.body,
        count == 1L,
        denied.status == 403
      )
    },
    test("no row in any table is left, and the other user keeps every one") {
      val anna = RowsOfUser("anna")
      for {
        found <- fixture
        _     <- RowsOfUser("ben").insertInto(found.database)
        bens  <- found.rowsOfEachTable
        _     <- anna.insertInto(found.database)
        both  <- found.rowsOfEachTable
        asked <- found.ask("anna")
        _     <- found.run
        left  <- found.rowsOfEachTable
        gone  <- found.progress("anna")
        files <- found.storage.deletedIds
        drift <-
          found.database.transact(
            sql"SELECT (SELECT count(*) FROM budget.heavy_storage_drift) + (SELECT count(*) FROM portfolio.heavy_storage_drift)"
              .query[Long]
              .run()
              .sum
          )
      } yield assertTrue(
        // So that a table that is added later is not forgotten here
        both.filter((table, rows) => rows == bens(table)).keySet ==
          Set("user_deletions", "budget.fx_rates", "portfolio.fx_rates"),
        asked.status == 202,
        asked.body.contains("requestedAt"),
        // And one new row: what the friend who lost the account is told
        left == bens.updatedWith("notification.notifications")(_.map(_ + 1)),
        gone.status == 404,
        files == Set(AttachmentId.assume(anna.id("attachment"))),
        drift == 0L
      )
    },
    test("what others share with the user stays theirs, and is no longer shared") {
      for {
        found  <- fixture
        _      <- RowsOfUser("ben").insertInto(found.database)
        before <- found.rowsOfEachTable
        _      <- found.ask("friend of ben") *> found.run
        _      <- found.ask("guest of ben") *> found.run
        after  <- found.rowsOfEachTable
      } yield assertTrue(
        before.filter((table, rows) => after(table) != rows).keySet ==
          Set("budget.account_shares", "budget.account_invitations")
      )
    },
    test("with accounts that others can see, the user is asked first") {
      val anna = RowsOfUser("anna")
      for {
        found   <- fixture
        _       <- anna.insertInto(found.database)
        refused <- found.ask("anna", query = "")
        denied  <- found.ask("anna", query = "?endSharing=false")
        wrong   <- found.ask("anna", query = "?endSharing=maybe")
        none    <- found.progress("anna")
        // Has only what others share, which is nothing to ask about
        friend <- found.ask("friend of anna", query = "")
        agreed <- found.ask("anna")
        again  <- found.ask("anna", query = "")
      } yield assertTrue(
        (refused.status, denied.status, wrong.status) == (409, 409, 400),
        refused.body.contains("\"error\":\"shared_accounts\""),
        refused.body.contains("\"error_description\":\"Others would lose"),
        refused.body.contains(anna.id("budget account").toString),
        refused.body.contains("\"members\":[\"friend of anna\"]"),
        // An invitation that nobody accepted takes nothing away from them
        !refused.body.contains("guest of anna"),
        none.status == 404,
        friend.status == 202,
        agreed.status == 202,
        again.body == agreed.body
      )
    },
    test("whoever loses an account is told once, without text of its owner, and as they wish") {
      val anna                                           = RowsOfUser("anna")
      def told(server: TestResourceServer, user: String) =
        server.call("GET", "/notifications", "notifications:read", user = user).map(_.body)
      for {
        found <- fixture
        _     <- anna.insertInto(found.database)
        _     <- found.execute(
               s"""INSERT INTO budget.accounts (id, owner_id, name, kind, currency)
                  |SELECT gen_random_uuid(), 'anna', 'Evil ' || n, 'checking', 'USD' FROM generate_series(1, 60) n""".stripMargin
             )
        _ <- found.execute(
               """INSERT INTO budget.account_shares (account_id, user_id)
                 |SELECT a.id, u FROM budget.accounts a, unnest(ARRAY['friend of anna', 'quiet']) u
                 |WHERE a.name LIKE 'Evil %'""".stripMargin
             )
        _ <- found.execute(
               """INSERT INTO notification.preferences (user_id, kind, in_app, email, web_push)
                 |VALUES ('quiet', 'shared_accounts_deleted', false, false, false)""".stripMargin
             )
        _      <- found.ask("anna") *> found.run
        friend <- told(found.server, "friend of anna")
        quiet  <- told(found.server, "quiet")
        guest  <- told(found.server, "guest of anna")
      } yield assertTrue(
        friend.split("shared_accounts_deleted", -1).length == 2,
        !friend.contains("Evil"),
        !friend.contains("\"anna\""),
        quiet == "[]",
        guest == "[]"
      )
    },
    test("only a user who has just logged in can ask for it, with the scope for it") {
      for {
        found   <- fixture
        now     <- Clock.instant
        without <- found.server.call("DELETE", "/me/data", Scope)
        old     <- found.server.call(
                 "DELETE",
                 "/me/data",
                 Scope,
                 authTime = Some(now.minusSeconds(600))
               )
        scope <- found.server.call(
                   "DELETE",
                   "/me/data",
                   "budget:read budget:write",
                   authTime = Some(now)
                 )
        rows <- found.rowsOfEachTable
      } yield assertTrue(
        (without.status, old.status, scope.status) == (401, 401, 403),
        old.headers.get("www-authenticate").exists(_.contains("insufficient_user_authentication")),
        rows("user_deletions") == 0L
      )
    },
    test("meanwhile the user can read and not write, and asking twice changes nothing") {
      val budget = "budget:read budget:write"
      val tag    = """{"name":"T"}"""
      for {
        found   <- fixture
        first   <- found.ask("anna")
        second  <- found.ask("anna")
        early   <- found.userDeletionService.deleteDue *> found.progress("anna")
        read    <- found.server.call("GET", "/budget/tags", budget, user = "anna")
        trash   <- found.server.call("GET", "/budget/trash", budget, user = "anna")
        empty   <- found.server.call("DELETE", "/budget/trash", budget, user = "anna")
        refused <- found.server.call("POST", "/budget/tags", budget, tag, "anna")
        ben     <- found.server.call("POST", "/budget/tags", budget, tag, "ben")
        _       <- found.run
        again   <- found.server.call("POST", "/budget/tags", budget, tag, "anna")
      } yield assertTrue(
        first.body == second.body,
        // Not before the requests that began earlier have ended
        early.status == 200,
        read.status == 200,
        trash.status == 200,
        empty.status == 409,
        refused.status == 409,
        ben.status == 201,
        again.status == 201
      )
    },
    test("the owner cannot change an asset's price source during deletion") {
      val scope = "portfolio:read portfolio:write"
      for {
        found   <- fixture
        created <- found.server.call(
                     "POST",
                     "/portfolio/assets",
                     scope,
                     """{"symbol":"A","name":"A","kind":"equity","currency":"USD"}""",
                     "anna"
                   )
        id <- ZIO
                .fromOption("\"id\":\"([^\"]+)\"".r.findFirstMatchIn(created.body).map(_.group(1)))
                .orElseFail(new IllegalStateException(created.body))
        path = s"/portfolio/own-assets/$id/price-source"
        set  =
          found.server.call("PUT", path, scope, """{"provider":"yahoo","symbol":"AAPL"}""", "anna")
        before  <- set
        _       <- found.ask("anna")
        during  <- set
        removed <- found.server.call("DELETE", path, scope, user = "anna")
      } yield assertTrue(before.status < 300, during.status == 409, removed.status == 409)
    },
    test("each reservation takes at most 50 files and the next one finishes the rest") {
      for {
        found <- fixture
        _     <- RowsOfUser("anna").insertInto(found.database)
        _     <- found.execute("""INSERT INTO budget.attachments
          (id, owner_id, transaction_id, file_name, media_type, size_bytes, created_at, stored_at)
          SELECT gen_random_uuid(), owner_id, transaction_id, file_name, media_type, size_bytes, created_at, stored_at
          FROM budget.attachments CROSS JOIN generate_series(1, 50) WHERE owner_id = 'anna'""")
        _       <- found.ask("anna") *> found.run
        first   <- found.storage.deletedIds
        waiting <- found.progress("anna")
        _       <- found.run
        all     <- found.storage.deletedIds
        done    <- found.progress("anna")
      } yield assertTrue(
        first.size == 50,
        waiting.status == 200,
        all.size == 51,
        done.status == 404
      )
    },
    test("a key written before V46 keeps duplicate protection without retaining the answer") {
      for {
        found <- fixture
        _     <-
          found.execute(
            """INSERT INTO request_keys (user_id, request_key, request_hash, created_at, status, answer)
            VALUES ('anna', 'legacy', sha256('x'), now(), 201, 'personal')"""
          )
        _     <- found.ask("anna") *> found.run
        count <-
          found.database.transact(
            sql"SELECT count(*) FROM request_keys WHERE request_key = 'legacy' AND answer IS NULL AND status = 201"
              .query[Long]
              .run()
              .sum
          )
      } yield assertTrue(count == 1L)
    },
    test("a file that the storage doesn't delete is tried again, and the user waits for it") {
      for {
        found   <- fixture
        _       <- RowsOfUser("anna").insertInto(found.database)
        _       <- found.storage.setDown(true)
        _       <- found.ask("anna") *> found.run
        waiting <- found.progress("anna")
        rows    <- found.rowsOfEachTable
        _       <- found.storage.setDown(false)
        _       <- found.run
        done    <- found.progress("anna")
        left    <- found.rowsOfEachTable
      } yield assertTrue(
        waiting.status == 200,
        rows("budget.transactions") == 0L,
        rows("budget.attachments") == 1L,
        done.status == 404,
        left("budget.attachments") == 0L
      )
    },
    test("more rows than one statement may delete go in several") {
      val anna = RowsOfUser("anna")
      for {
        found <- fixture
        _     <- anna.insertInto(found.database)
        _     <- found.execute(
               s"""INSERT INTO budget.transactions (id, owner_id, account_id, kind, amount_minor, tx_date, title, created_by)
                  |SELECT gen_random_uuid(), 'anna', '${anna.id(
                   "budget account"
                 )}', 'expense', n, '2026-01-01', 'T', 'anna'
                  |FROM generate_series(1, 2500) n""".stripMargin
             )
        _    <- found.ask("anna") *> ZIO.collectAllPar(List.fill(3)(found.run))
        done <- found.run *> found.progress("anna")
        rows <- found.rowsOfEachTable
      } yield assertTrue(done.status == 404, rows("budget.transactions") == 0L)
    }
  ) @@ TestAspect.withLiveClock

}
