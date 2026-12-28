package moneystack.service.money

import java.time.{LocalDate, ZoneOffset}
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.Client
import zio.test.*

import moneystack.config.ApplicationConfig.MigrationConfig
import moneystack.europeancentralbank.EuropeanCentralBankClient
import moneystack.model.money.{CurrencyCode, FxQuote, FxTable}
import moneystack.repository.budget.BudgetColumnCodecs.fxQuote
import moneystack.repository.budget.CatalogRepository
import moneystack.repository.money.ReferenceRateRepository
import moneystack.repository.portfolio.MarketRepository
import moneystack.Migrations
import resourceserver.infra.{CommonDatabase, CommonHttpClient}
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}
import resourceserver.model.database.{DatabaseUser, PoolSize}
import resourceserver.testkit.{TestDatabase, TestHttpsServer}
import resourceserver.testkit.TestHttpsServer.Answer
import com.augustnagro.magnum.*

/**
  * From the file of the central bank to our tables, with the database user that the job has in
  * production.
  */
object ReferenceRateServiceSpec extends ZIOSpecDefault {

  private val eur = CurrencyCode.EUR
  private val usd = CurrencyCode.USD
  private val gbp = CurrencyCode.GBP

  private val today = Clock.currentDateTime.map(_.withOffsetSameInstant(ZoneOffset.UTC).toLocalDate)

  private def file(date: LocalDate, dollar: String): String =
    s"""<Cube><Cube time="$date"><Cube currency="USD" rate="$dollar"/><Cube currency="GBP" rate="0.5"/></Cube>
       |<Cube time="${date.minusDays(
        1
      )}"><Cube currency="USD" rate="1.2"/></Cube></Cube>""".stripMargin

  /**
    * A database whose tables were there before the user of the job, who gets the rights from the
    * next run of the migrations.
    */
  private val databaseWithJobUser =
    for {
      _              <- TestDatabase.scoped() // Makes the user of the API
      testDatabase   <- TestDatabase.scoped(migrated = false)
      config          = testDatabase.config
      jobUser         = DatabaseUser.assume(s"${config.user}_rates")
      migrationConfig = MigrationConfig(DatabaseUser("postgres"), config.password)
      _              <- Migrations.run(migrationConfig, config)
      // For all databases of these tests, so it can be there already. Here at most once, because the tests share it
      _ <- testDatabase.transact {
             val _ = sql"""${SqlLiteral(
                 s"CREATE ROLE $jobUser LOGIN PASSWORD '${config.password.stringValue}'"
               )}""".update.run()
           }
      _           <- Migrations.run(migrationConfig, config)
      jobDatabase <-
        CommonDatabase.scoped(config.copy(user = jobUser, poolSize = PoolSize(1)))
      apiDatabase <- CommonDatabase.scoped(config)
    } yield Databases(testDatabase, jobDatabase, apiDatabase)

  private final case class Databases(
      testDatabase: TestDatabase,
      job: CommonDatabase,
      api: CommonDatabase
  )

  /**
    * The job, with a server that gives these answers and then repeats the last one.
    */
  private def service(answers: Answer*) =
    for {
      databases       <- ZIO.service[Databases]
      count            = AtomicInteger()
      testHttpsServer <-
        TestHttpsServer.start()(_ => Some(answers(count.getAndIncrement().min(answers.size - 1))))
      client <- CommonHttpClient.verifying(testHttpsServer.trust).build
    } yield ReferenceRateService(
      EuropeanCentralBankClient(
        CommonHttpClient(client.get[Client], PositiveDuration(5, SECONDS), ByteLimit(10000)),
        HttpsUrl.assume(testHttpsServer.url(""))
      ),
      ReferenceRateRepository(databases.job)
    )

  private def stored(table: String) =
    ZIO.serviceWithZIO[Databases](_.testDatabase.transact {
      sql"SELECT from_ccy, to_ccy, rate_date, rate FROM ${SqlLiteral(table)} ORDER BY to_ccy, rate_date"
        .query[FxQuote]
        .run()
        .toList
    })

  private val clean = ZIO.serviceWithZIO[Databases](_.testDatabase.transact {
    val _ = sql"TRUNCATE budget.fx_rates, portfolio.fx_rates".update.run()
  })

  def spec = suite("ReferenceRateService")(
    test("stores the rates in both tables once, and corrects one that changed") {
      for {
        _                    <- clean
        date                 <- today
        referenceRateService <- service(
                                  Answer(200, file(date, "1.25")),
                                  Answer(200, file(date, "1.25")),
                                  Answer(200, file(date, "1.26"))
                                )
        first     <- referenceRateService.update(None)
        second    <- referenceRateService.update(None)
        third     <- referenceRateService.update(None)
        budget    <- stored("budget.fx_rates")
        portfolio <- stored("portfolio.fx_rates")
      } yield assertTrue(
        first == 6,
        second == 0,
        third == 2,
        budget == List(
          FxQuote(eur, gbp, date, BigDecimal("0.5")),
          FxQuote(eur, usd, date.minusDays(1), BigDecimal("1.2")),
          FxQuote(eur, usd, date, BigDecimal("1.26"))
        ),
        portfolio == budget
      )
    },
    test("pounds are then converted to dollars, in the budget and in the portfolio") {
      for {
        _                    <- clean
        date                 <- today
        referenceRateService <- service(Answer(200, file(date, "1.25")))
        _                    <- referenceRateService.update(None)
        api                  <- ZIO.serviceWith[Databases](_.api)
        ofBudget             <- CatalogRepository(api).rates(List(gbp, usd))
        ofPortfolio          <- MarketRepository(api).fxRates(usd, List(gbp))
      } yield assertTrue(
        FxTable(ofBudget).rate(gbp, usd, date).contains(BigDecimal("2.5")),
        FxTable(ofPortfolio).rate(gbp, usd, date).contains(BigDecimal("2.5")),
        // No rate twice
        ofBudget.size == 3,
        ofPortfolio.size == 3
      )
    },
    test("tries again when the bank has a problem, and changes nothing when the file is wrong") {
      for {
        _         <- clean
        date      <- today
        recovered <- service(Answer(503, ""), Answer(200, file(date, "1.25")))
        broken    <- service(Answer(200, file(date, "0")))
        problem   <- broken.update(None).flip
        before    <- stored("budget.fx_rates")
        changed   <- recovered.update(None)
      } yield assertTrue(
        problem == EuropeanCentralBankClient.Failure.Malformed("A rate is not a number above zero"),
        before.isEmpty,
        changed == 6
      )
    },
    test("the user of the job can do nothing but add and correct rates") {
      val refused = List(
        "SELECT count(*) FROM budget.transactions",
        "SELECT count(*) FROM budget.accounts",
        "SELECT count(*) FROM portfolio.accounts",
        "SELECT count(*) FROM accounting.journal_entries",
        "SELECT count(*) FROM accounting.accountant",
        "SELECT count(*) FROM used_proof",
        "SELECT count(*) FROM flyway_schema_history",
        "INSERT INTO accounting.exchange_rates (currency, rate_date, rate) VALUES ('EUR', '2026-01-01', 1)",
        "DELETE FROM budget.fx_rates",
        "TRUNCATE portfolio.fx_rates",
        "UPDATE budget.fx_rates SET rate_date = '2026-01-01'",
        "UPDATE portfolio.fx_rates SET to_ccy = 'JPY'",
        "CREATE TABLE budget.mine (id INT)"
      )
      for {
        job     <- ZIO.serviceWith[Databases](_.job)
        allowed <-
          job.attemptConnect(sql"UPDATE budget.fx_rates SET rate = rate".update.run()).either
        problems <- ZIO.foreach(refused)(statement =>
                      job
                        .attemptConnect(sql"${SqlLiteral(statement)}".update.run())
                        .fold(
                          failure =>
                            Iterator
                              .iterate(Option(failure))(_.flatMap(cause => Option(cause.getCause)))
                              .takeWhile(_.isDefined)
                              .flatten
                              .collect { case found: java.sql.SQLException => found.getSQLState }
                              .mkString,
                          _ => "allowed"
                        )
                        .map(statement -> _)
                    )
      } yield assertTrue(
        allowed.isRight,
        problems.filterNot((_, state) => state == "42501") == Nil // insufficient_privilege
      )
    }
  ).provideSomeShared[Scope](ZLayer.scoped(databaseWithJobUser)) @@ TestAspect.sequential @@
    TestAspect.withLiveClock

}
