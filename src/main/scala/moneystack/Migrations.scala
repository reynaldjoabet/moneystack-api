package moneystack

import scala.jdk.CollectionConverters.*

import zio.{Task, ZIO}

import moneystack.config.ApplicationConfig.MigrationConfig
import org.flywaydb.core.api.MigrationVersion
import org.flywaydb.core.Flyway
import org.flywaydb.database.postgresql.PostgreSQLConfigurationExtension
import org.postgresql.ds.PGSimpleDataSource
import resourceserver.config.database.DatabaseConfig
import resourceserver.infra.LogContext
import resourceserver.model.database.DatabaseTls

/**
  * Brings the tables up to date, with the same files and settings as the job in
  * `deploy/migrations/job.yaml`, which does it in production.
  */
object Migrations {

  /**
    * @param database
    *   its user gets the rights on the tables that the API needs
    */
  def run(migrationConfig: MigrationConfig, database: DatabaseConfig): Task[Unit] =
    for {
      _      <- ZIO.logWarning("The server changes the tables itself: for development only")
      result <- ZIO.attemptBlocking(flyway(migrationConfig, database).migrate())
      _      <- ZIO.logInfo("The tables are up to date") @@
             LogContext.details("migrations" -> result.migrationsExecuted)
    } yield ()

  /**
    * @param target
    *   the last migration to run; a test stops earlier, to fill a database as an older release did
    */
  private[moneystack] def flyway(
      migrationConfig: MigrationConfig,
      database: DatabaseConfig,
      target: MigrationVersion = MigrationVersion.LATEST
  ): Flyway = {
    val settings = Flyway
      .configure(getClass.getClassLoader)
      .dataSource(dataSource(migrationConfig, database))
      // For a database that was started together with the server: after 1, 2 and 4 seconds. Flyway also tries a wrong
      // password again, so not longer
      .connectRetries(3)
      .locations("classpath:db/migration")
      .target(target)
      // afterMigrate.sql gives the rights on the newest tables
      .skipDefaultCallbacks(target ne MigrationVersion.LATEST)
      .placeholders(Map[String, String]("api_user" -> database.user).asJava)
    // Its lock would otherwise be an open transaction, which CREATE INDEX CONCURRENTLY waits for
    settings
      .getConfigurationExtension(classOf[PostgreSQLConfigurationExtension])
      .setTransactionalLock(false)
    settings.load()
  }

  private def dataSource(
      migrationConfig: MigrationConfig,
      database: DatabaseConfig
  ): PGSimpleDataSource = {
    val dataSource = PGSimpleDataSource()
    dataSource.setServerNames(Array[String | Null](database.host))
    dataSource.setPortNumbers(Array[Int](database.port))
    dataSource.setDatabaseName(database.name)
    dataSource.setUser(migrationConfig.owner)
    dataSource.setPassword(migrationConfig.password.stringValue)
    database.tls match {
      case DatabaseTls.Verified =>
        dataSource.setSslmode("verify-full")
        dataSource.setSslfactory("org.postgresql.ssl.DefaultJavaSSLFactory")
      case DatabaseTls.Disabled => dataSource.setSslmode("disable")
    }
    dataSource
  }

}
