package moneystack.testkit

import java.nio.file.{Files, Path}
import java.sql.SQLException

import zio.*

import moneystack.config.MigrationConfig
import moneystack.Migrations
import resourceserver.infra.PostgresDatabase
import resourceserver.model.database.{DatabaseUser, PoolSize}
import resourceserver.testkit.TestDatabase
import com.augustnagro.magnum.*

/**
  * An empty database as in production, for a program that is not the API.
  *
  * @param job
  *   with the user of that program, which `afterMigrate.sql` gave its rights
  * @param api
  *   with the user of the API
  * @param testDatabase
  *   for looking at the rows of all users, and adding some
  */
final case class TestJobDatabase(
    job: PostgresDatabase,
    api: PostgresDatabase,
    testDatabase: TestDatabase
) {

  /**
    * The codes of PostgreSQL for why it refuses this to the job. None when it does not.
    */
  def refusals(statement: String): UIO[List[String]] =
    job
      .connect(Frag(statement, Nil, FragWriter.empty).update.run())
      .sandbox
      .flip
      .map(cause => sqlStates(cause.failures ++ cause.defects))
      .orElseSucceed(Nil)

  private def sqlStates(errors: List[Throwable]): List[String] =
    errors
      .flatMap(error => List.unfold(Option(error))(_.map(found => found -> Option(found.getCause))))
      .collect { case error: SQLException => Option(error.getSQLState) }
      .flatten

}

object TestJobDatabase {

  val InsufficientPrivilege = "42501"

  /**
    * For a test that also runs the server: a database that has its tables already, with the user of
    * a program that is not the API.
    */
  def on(
      testDatabase: TestDatabase,
      ending: String,
      poolSize: PoolSize = PoolSize(4)
  ): RIO[Scope, PostgresDatabase] = {
    val jobUser = DatabaseUser.assume(s"${testDatabase.config.user}$ending")
    for {
      _      <- createUser(testDatabase, jobUser)
      grants <- ZIO.attemptBlocking(
                  Files.readString(Path.of("src/main/resources/db/migration/afterMigrate.sql"))
                )
      _ <- testDatabase.transact {
             // Two users of one test can get here at the same moment, and GRANT fails then
             val _ = sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(1)) AS l".query[Int].run()
             val _ = Frag(
               grants.replace("${api_user}", testDatabase.config.user),
               Nil,
               FragWriter.empty
             ).update.run()
           }
      job <- PostgresDatabase.scoped(testDatabase.config.copy(user = jobUser, poolSize = poolSize))
    } yield job
  }

  private def createUser(testDatabase: TestDatabase, jobUser: DatabaseUser): UIO[Unit] =
    testDatabase.transact {
      // For all databases of these tests, so it can be there already
      val _ = sql"""${SqlLiteral(
          s"DO $$$$ BEGIN CREATE ROLE $jobUser LOGIN PASSWORD '${testDatabase.config.password.stringValue}'; EXCEPTION WHEN duplicate_object OR unique_violation THEN NULL; END $$$$"
        )}""".update.run()
    }

  /**
    * @param ending
    *   of the name of the user, such as `_prices`
    */
  def scoped(ending: String, poolSize: PoolSize = PoolSize(1)): RIO[Scope, TestJobDatabase] =
    for {
      _            <- TestDatabase.scoped() // Makes the user of the API
      testDatabase <- TestDatabase.scoped(migrated = false)
      config        = testDatabase.config
      jobUser       = DatabaseUser.assume(s"${config.user}$ending")
      _            <- createUser(testDatabase, jobUser)
      _            <- Migrations.run(MigrationConfig(DatabaseUser("postgres"), config.password), config)
      job          <- PostgresDatabase.scoped(config.copy(user = jobUser, poolSize = poolSize))
      api          <- PostgresDatabase.scoped(config)
    } yield TestJobDatabase(job, api, testDatabase)

}
