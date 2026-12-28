package moneystack.testkit

import zio.*

import moneystack.model.money.CurrencyCode
import moneystack.service.accounting.*
import moneystack.service.budget.{InsightService, MoneyService, PlanService}
import moneystack.service.portfolio.{NetWorthService, PortfolioService}
import moneystack.FeatureLayers
import resourceserver.infra.CommonDatabase
import resourceserver.model.database.PoolSize
import resourceserver.testkit.TestDatabase

/**
  * The services of each feature as the server puts them together, over an empty database of their
  * own.
  */
object TestServices {

  final case class Portfolio(portfolio: PortfolioService, netWorth: NetWorthService)

  final case class Budget(money: MoneyService, plans: PlanService, insights: InsightService)

  final case class Accounting(
      ledger: LedgerService,
      catalog: CatalogService,
      trade: TradeService,
      banking: BankingService,
      workflow: WorkflowService,
      cash: CashService
  )

  private val database: TaskLayer[CommonDatabase] = ZLayer.scoped(
    TestDatabase
      .scoped()
      // Many tests run at the same moment
      .flatMap(made => CommonDatabase.scoped(made.config.copy(poolSize = PoolSize(4))))
  )

  val portfolio: TaskLayer[Portfolio] =
    database >>> FeatureLayers.portfolioServices >>> ZLayer.derive[Portfolio]

  val budget: TaskLayer[Budget] =
    database >>> FeatureLayers.budgetServices >>> ZLayer.derive[Budget]

  val accounting: TaskLayer[Accounting & CommonDatabase] =
    ZLayer.make[Accounting & CommonDatabase](
      database,
      ZLayer.succeed(CurrencyCode.USD),
      FeatureLayers.accountingServices,
      ZLayer.derive[Accounting]
    )

}
