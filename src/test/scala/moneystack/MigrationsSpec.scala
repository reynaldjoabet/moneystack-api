package moneystack

import zio.*
import zio.test.*

import com.augustnagro.magnum.*
import moneystack.config.ApplicationConfig.MigrationConfig
import moneystack.testkit.TestApiServer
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
      } yield assertTrue(before.isFailure, count >= 24L, invalid == 0L, wallet.status == 201)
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
    test("fails with the user of the API, who may not make tables") {
      for {
        database       <- emptyDatabase
        migrationConfig = MigrationConfig(database.config.user, database.config.password)
        result         <- Migrations.run(migrationConfig, database.config).flip
      } yield assertTrue(result.getMessage.contains("permission denied"))
    }
  ) @@ TestAspect.withLiveClock

}
