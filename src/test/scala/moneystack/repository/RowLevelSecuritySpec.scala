package moneystack.repository

import java.sql.SQLException
import java.util.concurrent.{CountDownLatch, TimeUnit}

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.testkit.{RowsOfUser, TestApiServer, TestJobDatabase}
import resourceserver.infra.PostgresDatabase
import resourceserver.model.database.{DatabaseUser, PoolSize}
import resourceserver.model.jose.Subject
import resourceserver.testkit.TestDatabase

/**
  * That PostgreSQL itself keeps users apart. The queries here have no condition on the user, as if
  * somebody had forgotten it.
  */
object RowLevelSecuritySpec extends ZIOSpecDefault {

  private val anna = Subject("anna")
  private val ben  = Subject("ben")

  private val NoUser                = "TN001"
  private val InsufficientPrivilege = "42501"

  private val annasRows = RowsOfUser("anna")

  private final case class Fixture(
      testDatabase: TestDatabase,
      api: PostgresDatabase,
      userDatabase: UserDatabase
  )

  /**
    * With one connection, which all users of a test get one after the other.
    */
  private val fixture =
    for {
      testDatabase <- TestDatabase.scoped()
      _            <- annasRows.insertInto(testDatabase)
      api          <- PostgresDatabase.scoped(testDatabase.config.copy(poolSize = PoolSize(1)))
      userDatabase <- UserDatabase.make(api)
    } yield Fixture(testDatabase, api, userDatabase)

  private def sql(text: String): Frag = Frag(text, Nil, FragWriter.empty)

  private def count(table: String)(using DbCon): Long =
    sql(s"SELECT count(*) FROM $table").query[Long].run().sum

  /**
    * The codes of PostgreSQL for why it refuses this.
    */
  private def refusal(work: UIO[Any]): UIO[List[String]] =
    work.sandbox.flip
      .map(
        _.defects
          .flatMap(defect => List.unfold(Option(defect))(_.map(e => e -> Option(e.getCause))))
          .collect { case error: SQLException => Option(error.getSQLState) }
          .flatten
      )
      .orElseSucceed(Nil)

  private val tablesWithPolicies =
    sql(
      s"""SELECT c.oid::regclass::text FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
         |WHERE c.relkind IN ('r', 'p') AND c.relrowsecurity AND EXISTS (SELECT FROM pg_policy p WHERE p.polrelid = c.oid)
         |  AND n.nspname IN (${RowsOfUser.Schemas
          .mkString("'", "', '", "'")}) ORDER BY 1""".stripMargin
    )

  // Observe the waiter in PostgreSQL, rather than guessing how long the second fiber takes to start.
  private def waitingForLock(found: Fixture): UIO[Boolean] =
    found.testDatabase
      .transact(
        sql("""SELECT EXISTS (SELECT FROM pg_locks WHERE locktype = 'advisory' AND NOT granted
            AND database = (SELECT oid FROM pg_database WHERE datname = current_database()))""")
          .query[Boolean]
          .run()
          .contains(true)
      )
      .repeatUntil(identity)
      .timeout(2.seconds)
      .map(_.contains(true))

  private def hold(started: CountDownLatch, release: CountDownLatch): Unit = {
    started.countDown()
    require(release.await(5, TimeUnit.SECONDS))
  }

  def spec = suite("Row-level security")(
    test("a writer waiting for deletion sees the newly committed request") {
      for {
        found    <- fixture
        other    <- PostgresDatabase.scoped(found.testDatabase.config).flatMap(UserDatabase.make)
        started   = new CountDownLatch(1)
        release   = new CountDownLatch(1)
        deletion <- found.userDatabase
                      .requestDeletion[Nothing, Unit](anna) {
                        val _ = sql(
                          "INSERT INTO user_deletions(user_id, requested_at, next_step_at) VALUES ('anna', now(), now())"
                        ).update.run()
                        hold(started, release)
                        Right(())
                      }
                      .fork
        ready  <- ZIO.attemptBlocking(started.await(3, TimeUnit.SECONDS))
        writer <-
          other.transactAs(anna)(sql("DELETE FROM budget.tags WHERE false").update.run()).exit.fork
        waiting <- waitingForLock(found).ensuring(ZIO.succeed(release.countDown()))
        _       <- deletion.join
        result  <- writer.join
        read    <- other.readAs(anna)(count("budget.tags"))
        blocked <-
          refusal(other.readAs(anna)(sql("DELETE FROM budget.tags WHERE false").update.run()))
      } yield assertTrue(
        ready,
        waiting,
        result.causeOption.exists(_.defects.contains(UserDatabase.BeingDeleted)),
        read > 0,
        blocked.contains("25006")
      )
    },
    test("deletion waits for an existing writer while another ordinary writer can proceed") {
      for {
        found      <- fixture
        other      <- PostgresDatabase.scoped(found.testDatabase.config).flatMap(UserDatabase.make)
        started     = new CountDownLatch(1)
        release     = new CountDownLatch(1)
        first      <- found.userDatabase.transactAs(anna)(hold(started, release)).fork
        ready      <- ZIO.attemptBlocking(started.await(3, TimeUnit.SECONDS))
        concurrent <- other.transactAs(anna)(true)
        now        <- Clock.instant
        deletion   <- UserDeletionRepository(other).request(anna, true, now, now).either.fork
        waiting    <- waitingForLock(found).ensuring(ZIO.succeed(release.countDown()))
        _          <- first.join
        result     <- deletion.join
      } yield assertTrue(ready, concurrent, waiting, result.isRight)
    },
    test("every table has policies, except those that belong to nobody") {
      for {
        found  <- fixture
        tables <-
          found.testDatabase.transact(
            sql(
              s"""SELECT c.oid::regclass::text FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
                 |WHERE c.relkind IN ('r', 'p') AND n.nspname IN (${RowsOfUser.Schemas
                  .mkString("'", "', '", "'")})""".stripMargin
            ).query[String].run().toSet
          )
        secured <- found.testDatabase.transact(tablesWithPolicies.query[String].run().toSet)
        views   <- found.testDatabase.transact(
                   sql(
                     """SELECT c.oid::regclass::text FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
                       |WHERE c.relkind IN ('v', 'm') AND n.nspname NOT IN ('pg_catalog', 'information_schema')
                       |  AND NOT coalesce(c.reloptions, '{}') @> '{security_invoker=true}'""".stripMargin
                   ).query[String].run().toList
                 )
      } yield assertTrue(tables -- secured == RowsOfUser.SharedTables, views.isEmpty)
    },
    test("the user of the API owns nothing and can't skip the policies") {
      for {
        found <- fixture
        role  <-
          found.testDatabase.transact(
            sql(
              """SELECT (SELECT count(*) FROM pg_roles WHERE rolname = 'resource_server' AND (rolsuper OR rolbypassrls))
                |     + (SELECT count(*) FROM pg_class WHERE relowner = 'resource_server'::regrole)""".stripMargin
            ).query[Long].run().sum
          )
        allowed <- UserDatabase.requirePolicies(found.api).either
        owner   <- PostgresDatabase.scoped(
                   found.testDatabase.config
                     .copy(user = DatabaseUser("postgres"), poolSize = PoolSize(1))
                 )
        refused <- UserDatabase.requirePolicies(owner).either
      } yield assertTrue(role == 0L, allowed.isRight, refused.isLeft)
    },
    test("without a user, every table answers an error and not an empty list") {
      for {
        found   <- fixture
        tables  <- found.testDatabase.transact(tablesWithPolicies.query[String].run().toList)
        answers <- ZIO.foreach(tables)(table =>
                     refusal(found.userDatabase.connectWithoutUser(count(table))).map(table -> _)
                   )
        readable = answers.filterNot((_, codes) => codes.contains(NoUser)).map((table, _) => table)
      } yield assertTrue(
        tables.size > 45,
        // Whose asset it is can be read by all. Nobody waits for a deletion here, so there is nothing to refuse
        readable.toSet == Set("portfolio.own_assets", "user_deletions")
      )
    },
    test("a user finds all rows of their own, and another user on the same connection none") {
      for {
        found  <- fixture
        tables <- found.testDatabase
                    .transact(tablesWithPolicies.query[String].run().toList)
                    .map(_.filterNot(Set("portfolio.own_assets", "user_deletions")))
        all   <- ZIO.foreach(tables)(table => found.testDatabase.transact(table -> count(table)))
        annas <-
          ZIO.foreach(tables)(table => found.userDatabase.transactAs(anna)(table -> count(table)))
        bens <-
          ZIO.foreach(tables)(table => found.userDatabase.transactAs(ben)(table -> count(table)))
        again <-
          ZIO.foreach(tables)(table => found.userDatabase.transactAs(anna)(table -> count(table)))
        nobody <- refusal(found.userDatabase.connectWithoutUser(count("budget.transactions")))
      } yield assertTrue(
        all.filter((_, rows) => rows == 0).isEmpty,
        annas == all,
        again == all,
        bens.filter((_, rows) => rows != 0).isEmpty,
        nobody.contains(NoUser)
      )
    },
    test("another user can't change or delete anything, and can't add rows for the first") {
      for {
        found  <- fixture
        tables <- found.testDatabase.transact(tablesWithPolicies.query[String].run().toList)
        // Not readable by the API as rows to change: only triggers write the counters
        changeable = tables.filterNot(_.endsWith("user_heavy_storage"))
        before    <- ZIO.foreach(tables)(table => found.testDatabase.transact(count(table)))
        deleted   <- ZIO.foreach(changeable)(table =>
                     found.userDatabase.transactAs(ben)(sql(s"DELETE FROM $table").update.run())
                   )
        after <- ZIO.foreach(tables)(table => found.testDatabase.transact(count(table)))
        owned <-
          ZIO.foreach(List("budget.transactions", "portfolio.goals", "budget.accounts"))(table =>
            found.userDatabase.transactAs(ben)(
              sql(s"UPDATE $table SET owner_id = 'ben'").update.run()
            )
          )
        inserted <-
          ZIO.foreach(
            List(
              "INSERT INTO budget.tags (id, owner_id, name) VALUES (gen_random_uuid(), 'anna', 'X')",
              // Their own row, in the account of somebody else: the foreign key would allow it
              s"""INSERT INTO budget.transactions (id, owner_id, account_id, kind, amount_minor, tx_date, title, created_by)
                           |VALUES (gen_random_uuid(), 'ben', '${annasRows
                  .id("budget account")}', 'expense', 1, '2026-01-01', 'X', 'ben')""".stripMargin,
              s"INSERT INTO portfolio.balance_snapshots (account_id, snapshot_date, balance) VALUES ('${annasRows
                  .id("investment account")}', '2026-02-02', 5)",
              s"INSERT INTO budget.account_shares (account_id, user_id) VALUES ('${annasRows.id("budget account")}', 'ben')",
              s"INSERT INTO budget.account_invitations (account_id, user_id) VALUES ('${annasRows.id("budget account")}', 'ben')",
              s"INSERT INTO portfolio.own_assets (asset_id, owner_id, symbol) VALUES ('${annasRows.id("asset")}', 'anna', 'X')"
            )
          )(statement => refusal(found.userDatabase.transactAs(ben)(sql(statement).update.run())))
      } yield assertTrue(
        deleted.forall(_ == 0),
        before == after,
        owned.forall(_ == 0),
        inserted.forall(_.contains(InsufficientPrivilege))
      )
    },
    test("who is given a share reads the account and its transactions, and changes nothing") {
      val friend  = Subject("friend of anna")
      val guest   = Subject("guest of anna")
      val readers = List("budget.accounts", "budget.transactions", "budget.transaction_splits")
      for {
        found <- fixture
        seen  <- ZIO.foreach(readers)(table => found.userDatabase.transactAs(friend)(count(table)))
        names <- found.userDatabase.transactAs(friend)(
                   count("budget.categories") + count("budget.payees") + count("budget.tags")
                 )
        files  <- found.userDatabase.transactAs(friend)(count("budget.attachments"))
        others <- ZIO.foreach(List("budget.budgets", "budget.rules", "budget.bank_connections"))(
                    table => found.userDatabase.transactAs(friend)(count(table))
                  )
        changed <- ZIO.foreach(readers)(table =>
                     found.userDatabase.transactAs(friend)(
                       sql(s"DELETE FROM $table").update.run()
                     )
                   )
        offered <- ZIO.foreach(readers)(table => found.userDatabase.transactAs(guest)(count(table)))
      } yield assertTrue(
        // Not the account that is not shared
        seen == List(1L, 3L, 1L),
        names == 4L,
        files == 1L,
        others.forall(_ == 0L),
        changed.forall(_ == 0),
        offered == List(1L, 0L, 0L)
      )
    },
    test("the clean-up sees only the tables that it cleans, and removes only what may go") {
      for {
        found  <- fixture
        tables <- found.testDatabase.transact(tablesWithPolicies.query[String].run().toList)
        seen   <- ZIO.foreach(tables)(table =>
                  refusal(found.userDatabase.transactForCleanup(count(table))).map(table -> _)
                )
        removed <- found.userDatabase.transactForCleanup(
                     sql("DELETE FROM budget.attachments").update.run() +
                       sql("DELETE FROM request_keys").update.run() +
                       sql("DELETE FROM budget.transactions").update.run()
                   )
      } yield assertTrue(
        seen.collect { case (table, Nil) => table }.toSet ==
          Set(
            "budget.attachments",
            "budget.transactions",
            // With their transactions
            "budget.transaction_splits",
            "budget.transaction_trash",
            "portfolio.own_assets",
            "request_keys",
            "user_deletions"
          ),
        removed == 0
      )
    },
    test("bank imports respect pending deletion without access to other deletion records") {
      for {
        found  <- fixture
        worker <- TestJobDatabase.on(found.testDatabase, "_bank_sync").flatMap(UserDatabase.make)
        now    <- Clock.instant
        _      <- UserDeletionRepository(found.userDatabase)
               .request(anna, true, now, now)
               .orDieWith(_ => new IllegalStateException("request refused"))
        blocked <- worker.transactAs(anna)(true).exit
        visible <- worker.transactAs(ben)(
                     sql("SELECT user_id FROM public.user_deletions").query[String].run()
                   )
      } yield assertTrue(
        blocked.causeOption.exists(_.defects.contains(UserDatabase.BeingDeleted)),
        visible.isEmpty
      )
    },
    test("the jobs work for all users") {
      for {
        found  <- fixture
        worker <- TestJobDatabase.on(found.testDatabase, "_bank_sync").flatMap(UserDatabase.make)
        rows   <- worker.connectWithoutUser(
                  count("budget.transactions") + count("budget.bank_connections")
                )
      } yield assertTrue(rows == 4L)
    },
    test("the server starts with the user that the policies hold for") {
      TestDatabase
        .scoped()
        .flatMap(testDatabase => TestApiServer.start(Some(testDatabase)))
        .as(assertCompletes)
    }
  ) @@ TestAspect.withLiveClock

}
