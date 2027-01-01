package moneystack.testkit

import zio.*

import moneystack.model.money.CurrencyCode
import moneystack.repository.UserDatabase
import moneystack.service.accounting.*
import moneystack.service.budget.{
  BudgetPlanService,
  InsightService,
  MergeService,
  MoneyService,
  TransactionTemplateService
}
import moneystack.service.portfolio.{NetWorthService, PortfolioService, VentureService}
import moneystack.FeatureLayers
import resourceserver.infra.PostgresDatabase
import resourceserver.model.database.PoolSize
import resourceserver.testkit.TestDatabase

/**
  * The services of each feature as the server puts them together, over an empty database of their
  * own.
  */
object TestServices {

  private val database: TaskLayer[PostgresDatabase] = ZLayer.scoped(
    TestDatabase
      .scoped()
      // Many tests run at the same moment
      .flatMap(made => PostgresDatabase.scoped(made.config.copy(poolSize = PoolSize(4))))
  )

  private val userDatabase: TaskLayer[UserDatabase] = database >>> UserDatabase.layer

  val portfolio: TaskLayer[PortfolioServices] =
    userDatabase >>> FeatureLayers.portfolioServices >>> ZLayer.derive[PortfolioServices]

  val budget: TaskLayer[BudgetServices] =
    userDatabase >>> FeatureLayers.budgetServices >>> ZLayer.derive[BudgetServices]

  val accounting: TaskLayer[AccountingServices & PostgresDatabase] =
    ZLayer.make[AccountingServices & PostgresDatabase](
      database,
      UserDatabase.layer,
      ZLayer.succeed(CurrencyCode.USD),
      FeatureLayers.accountingServices,
      ZLayer.derive[AccountingServices]
    )

}
