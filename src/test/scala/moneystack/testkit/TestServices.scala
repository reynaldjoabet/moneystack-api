package moneystack.testkit

import zio.*

import moneystack.model.money.CurrencyCode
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
import resourceserver.infra.CommonDatabase
import resourceserver.model.database.PoolSize
import resourceserver.testkit.TestDatabase

/**
  * The services of each feature as the server puts them together, over an empty database of their
  * own.
  */
object TestServices {

  final case class PortfolioServices(
      portfolio: PortfolioService,
      netWorth: NetWorthService,
      ventures: VentureService
  )

  final case class BudgetServices(
      money: MoneyService,
      plans: BudgetPlanService,
      insights: InsightService,
      merges: MergeService,
      templates: TransactionTemplateService
  )

  final case class AccountingServices(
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

  val portfolio: TaskLayer[PortfolioServices] =
    database >>> FeatureLayers.portfolioServices >>> ZLayer.derive[PortfolioServices]

  val budget: TaskLayer[BudgetServices] =
    database >>> FeatureLayers.budgetServices >>> ZLayer.derive[BudgetServices]

  val accounting: TaskLayer[AccountingServices & CommonDatabase] =
    ZLayer.make[AccountingServices & CommonDatabase](
      database,
      ZLayer.succeed(CurrencyCode.USD),
      FeatureLayers.accountingServices,
      ZLayer.derive[AccountingServices]
    )

}
