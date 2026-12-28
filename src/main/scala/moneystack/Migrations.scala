package moneystack

import scala.jdk.CollectionConverters.*

import zio.{Task, ZIO}

import moneystack.config.ApplicationConfig.MigrationConfig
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
  def run(config: MigrationConfig, database: DatabaseConfig): Task[Unit] =
    for {
      _      <- ZIO.logWarning("The server changes the tables itself: for development only")
      result <- ZIO.attemptBlocking(flyway(config, database).migrate())
      _      <- ZIO.logInfo("The tables are up to date") @@
             LogContext.details("migrations" -> result.migrationsExecuted)
    } yield ()

  private def flyway(config: MigrationConfig, database: DatabaseConfig): Flyway = {
    val settings = Flyway
      .configure(getClass.getClassLoader)
      .dataSource(dataSource(config, database))
      // For a database that was started together with the server: after 1, 2 and 4 seconds. Flyway also tries a wrong
      // password again, so not longer
      .connectRetries(3)
      .locations("classpath:db/migration")
      .placeholders(Map[String, String]("api_user" -> database.user).asJava)
    // Its lock would otherwise be an open transaction, which CREATE INDEX CONCURRENTLY waits for
    settings
      .getConfigurationExtension(classOf[PostgreSQLConfigurationExtension])
      .setTransactionalLock(false)
    settings.load()
  }

  private def dataSource(config: MigrationConfig, database: DatabaseConfig): PGSimpleDataSource = {
    val dataSource = PGSimpleDataSource()
    dataSource.setServerNames(Array[String | Null](database.host))
    dataSource.setPortNumbers(Array[Int](database.port))
    dataSource.setDatabaseName(database.name)
    dataSource.setUser(config.owner)
    dataSource.setPassword(config.password.stringValue)
    database.tls match {
      case DatabaseTls.Verified =>
        dataSource.setSslmode("verify-full")
        dataSource.setSslfactory("org.postgresql.ssl.DefaultJavaSSLFactory")
      case DatabaseTls.Disabled => dataSource.setSslmode("disable")
    }
    dataSource
  }

}
