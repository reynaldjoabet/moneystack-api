package moneystack.testkit

import java.sql.SQLException

import zio.*

import moneystack.config.ApplicationConfig.MigrationConfig
import moneystack.Migrations
import resourceserver.infra.CommonDatabase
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
  */
final case class TestJobDatabase(job: CommonDatabase, api: CommonDatabase) {

  /**
    * The codes of PostgreSQL for why it refuses this to the job. None when it does not.
    */
  def refusals(statement: String): UIO[List[String]] =
    job
      .attemptConnect(Frag(statement, Nil, FragWriter.empty).update.run())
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
    * @param ending
    *   of the name of the user, such as `_prices`
    */
  def scoped(ending: String, poolSize: PoolSize = PoolSize(1)): RIO[Scope, TestJobDatabase] =
    for {
      _            <- TestDatabase.scoped() // Makes the user of the API
      testDatabase <- TestDatabase.scoped(migrated = false)
      config        = testDatabase.config
      jobUser       = DatabaseUser.assume(s"${config.user}$ending")
      _            <- testDatabase.transact {
             // For all databases of these tests, so it can be there already
             val _ = sql"""${SqlLiteral(
                 s"DO $$$$ BEGIN CREATE ROLE $jobUser LOGIN PASSWORD '${config.password.stringValue}'; EXCEPTION WHEN duplicate_object OR unique_violation THEN NULL; END $$$$"
               )}""".update.run()
           }
      _   <- Migrations.run(MigrationConfig(DatabaseUser("postgres"), config.password), config)
      job <- CommonDatabase.scoped(config.copy(user = jobUser, poolSize = poolSize))
      api <- CommonDatabase.scoped(config)
    } yield TestJobDatabase(job, api)

}
