package moneystack

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.config.ApplicationConfig.MigrationConfig
import moneystack.testkit.TestApiServer
import org.flywaydb.core.api.MigrationVersion
import resourceserver.model.database.DatabaseUser
import resourceserver.testkit.TestDatabase

/**
  * What the server does with an empty database in development.
  */
object MigrationsSpec extends ZIOSpecDefault {

  // The administrator of the test database, who has the same password as the user of the API
  private def ownerOf(database: TestDatabase) =
    MigrationConfig(DatabaseUser("postgres"), database.config.password)

  // The first one makes the user of the API
  private val emptyDatabase = TestDatabase.scoped() *> TestDatabase.scoped(migrated = false)

  private def applied(database: TestDatabase) = database.transact {
    sql"SELECT count(*) FROM flyway_schema_history WHERE success AND version IS NOT NULL"
      .query[Long]
      .run()
      .sum
  }

  def spec = suite("Migrations")(
    test("makes the tables in an empty database, and the server starts and stores with them") {
      for {
        database <- emptyDatabase
        before   <- TestApiServer.start(Some(database)).exit
        _        <- Migrations.run(ownerOf(database), database.config)
        count    <- applied(database)
        invalid  <- database.transact {
                     sql"SELECT count(*) FROM pg_index WHERE NOT indisvalid".query[Long].run().sum
                   }
        server <- TestApiServer.start(Some(database))
        wallet <- server.call(
                    "POST",
                    "/budget/wallets",
                    "budget:write",
                    """{"name":"Cash","kind":"checking","currency":"USD"}""",
                    "anna"
                  )
      } yield assertTrue(before.isFailure, count >= 25L, invalid == 0L, wallet.status == 201)
    },
    test("changes nothing the second time") {
      for {
        database <- emptyDatabase
        _        <- Migrations.run(ownerOf(database), database.config)
        first    <- applied(database)
        _        <- Migrations.run(ownerOf(database), database.config)
        second   <- applied(database)
      } yield assertTrue(first == second)
    },
    test("schedules become recurring transactions, also in what is in the trash") {
      val wallet    = "00000000-0000-0000-0000-000000000001"
      val recurring = "00000000-0000-0000-0000-000000000002"
      val paid      = "00000000-0000-0000-0000-000000000003"
      val trashed   = "00000000-0000-0000-0000-000000000004"
      val inTrash   =
        s"""{"id":"$trashed","ownerId":"anna","walletId":"$wallet","kind":"expense","amountMinor":500,"date":"2026-02-01",
           |"title":"Gym","categorySource":"schedule","tags":[],"splits":[],"scheduleId":"$recurring","dueDate":"2026-02-01",
           |"excludedBudgets":[],"createdBy":"anna","createdAt":"2026-02-01T00:00:00Z"}""".stripMargin
      for {
        database <- emptyDatabase
        _        <- ZIO.attemptBlocking(
               Migrations
                 .flyway(ownerOf(database), database.config, MigrationVersion.fromVersion("24"))
                 .migrate()
             )
        _ <-
          database.transact {
            List(
              s"INSERT INTO budget.wallets (id, owner_id, name, kind, currency) VALUES ('$wallet', 'anna', 'Main', 'checking', 'USD')",
              s"""INSERT INTO budget.schedules (id, owner_id, kind, title, wallet_id, tx_kind, amount_minor, frequency, start_date)
                    |VALUES ('$recurring', 'anna', 'bill', 'Gym', '$wallet', 'expense', 500, 'monthly', '2026-01-01')""".stripMargin,
              s"""INSERT INTO budget.transactions (id, owner_id, wallet_id, kind, amount_minor, tx_date, title, category_source, schedule_id, due_date, created_by)
                    |VALUES ('$paid', 'anna', '$wallet', 'expense', 500, '2026-01-01', 'Gym', 'schedule', '$recurring', '2026-01-01', 'anna')""".stripMargin,
              s"INSERT INTO budget.transaction_trash (id, owner_id, wallet_id, data) VALUES ('$trashed', 'anna', '$wallet', '$inTrash')"
            ).foreach(statement => sql"${SqlLiteral(statement)}".update.run())
          }
        _        <- Migrations.run(ownerOf(database), database.config)
        oldNames <- database.transact {
                      sql"""SELECT relname::text FROM pg_class WHERE relnamespace = 'budget'::regnamespace AND relname LIKE '%schedule%'
                            UNION ALL SELECT conname::text FROM pg_constraint
                              WHERE connamespace = 'budget'::regnamespace
                                AND (conname LIKE '%schedule%' OR pg_get_constraintdef(oid) LIKE '%schedule%')
                            UNION ALL SELECT attname::text FROM pg_attribute JOIN pg_class ON pg_class.oid = attrelid
                              WHERE relnamespace = 'budget'::regnamespace AND relkind = 'r' AND attname LIKE '%schedule%'"""
                        .query[String]
                        .run()
                        .toList
                    }
        server <- TestApiServer.start(Some(database))
        call    = (method: String, path: String) =>
                 server.call(method, path, "budget:read budget:write", "", "anna")
        restored <- call("POST", s"/budget/trash/$trashed/restore")
        listed   <- call("GET", "/budget/transactions?from=2026-01-01&to=2026-12-31")
        found    <- call("GET", "/budget/recurring-transactions")
      } yield assertTrue(
        oldNames.isEmpty,
        restored.status == 200,
        s""""recurringTransactionId":"$recurring"""".r.findAllIn(listed.body).size == 2,
        """"categorySource":"recurring"""".r.findAllIn(listed.body).size == 2,
        found.body.contains(recurring)
      )
    },
    test("fails with the user of the API, who may not make tables") {
      for {
        database       <- emptyDatabase
        migrationConfig = MigrationConfig(database.config.user, database.config.password)
        result         <- Migrations.run(migrationConfig, database.config).flip
      } yield assertTrue(result.getMessage.contains("permission denied"))
    }
  ) @@ TestAspect.withLiveClock

}
