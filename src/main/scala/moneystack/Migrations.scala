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
             LogContext.kv("migrations" -> result.migrationsExecuted)
    } yield ()

  private def flyway(config: MigrationConfig, database: DatabaseConfig): Flyway = {
    val settings = Flyway
      .configure(getClass.getClassLoader)
      .dataSource(source(config, database))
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

  private def source(config: MigrationConfig, database: DatabaseConfig): PGSimpleDataSource = {
    val source = PGSimpleDataSource()
    source.setServerNames(Array[String | Null](database.host))
    source.setPortNumbers(Array[Int](database.port))
    source.setDatabaseName(database.name)
    source.setUser(config.owner)
    source.setPassword(config.password.stringValue)
    database.tls match {
      case DatabaseTls.Verified =>
        source.setSslmode("verify-full")
        source.setSslfactory("org.postgresql.ssl.DefaultJavaSSLFactory")
      case DatabaseTls.Disabled => source.setSslmode("disable")
    }
    source
  }

}
