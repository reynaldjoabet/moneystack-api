package moneystack

import zio.*

import moneystack.attachments.AttachmentStorage
import moneystack.config.{MoneyConfig, UsageConfig}
import moneystack.http.middleware.UsageLimitMiddleware
import moneystack.http.routes.accounting.AccountingRoutes
import moneystack.http.routes.budget.{AttachmentRoutes, BankConnectionRoutes, BudgetRoutes}
import moneystack.http.routes.notification.NotificationRoutes
import moneystack.http.routes.portfolio.PortfolioRoutes
import moneystack.http.routes.FeatureRoutes
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.VapidPublicKey
import moneystack.repository.accounting.AccountantRepository
import moneystack.repository.budget as budgetRepository
import moneystack.repository.notification.NotificationRepository
import moneystack.repository.portfolio as portfolioRepository
import moneystack.repository.UsageRepository
import moneystack.service.accounting.*
import moneystack.service.budget.{
  AttachmentService,
  BankAccess,
  BankConnectionService,
  BudgetDataLoader,
  BudgetPlanService,
  InsightService,
  MergeService,
  MoneyService,
  TransactionTemplateService
}
import moneystack.service.notification.NotificationService
import moneystack.service.portfolio.{
  GoalService,
  NetWorthService,
  PortfolioService,
  PriceAlertService,
  VentureService
}
import resourceserver.http.middleware.ConcurrencyLimitMiddleware
import resourceserver.http.profile.ProfileRoutes
import resourceserver.http.ApiDefinition
import resourceserver.infra.PostgresDatabase
import resourceserver.model.ClientId

/**
  * Puts the parts of portfolio, budget and accounting together, over one database.
  */
private[moneystack] object FeatureLayers {

  // The newest table of each migration that this version needs
  private val NeededTables =
    List(
      "portfolio.watchlist",
      "budget.transfer_rejections",
      "accounting.reconciled_lines",
      "portfolio.own_assets",
      "budget.recurring_transactions",
      "budget.rejected_recurring_transactions",
      "budget.account_invitations",
      "budget.merged_accounts",
      "budget.transaction_templates",
      "portfolio.venture_events",
      "portfolio.price_sources",
      "notification.deliveries",
      "budget.attachments",
      "budget.bank_connections",
      "budget.user_heavy_storage",
      "portfolio.user_heavy_storage",
      "budget.heavy_storage_drift",
      "portfolio.heavy_storage_drift"
    )

  /**
    * Fails when a migration is missing, or when the books are kept in another currency.
    */
  def layer(
      moneyConfig: MoneyConfig,
      usageConfig: UsageConfig,
      vapidPublicKey: Option[VapidPublicKey],
      attachmentStorage: Option[AttachmentStorage],
      bankAccess: Option[BankAccess],
      marketDataClientIds: Option[Set[ClientId]]
  ): RLayer[PostgresDatabase, FeatureRoutes] =
    ZLayer(ZIO.serviceWithZIO[PostgresDatabase](_.requireTables(NeededTables))) >>>
      ZLayer.makeSome[PostgresDatabase, FeatureRoutes](
        ZLayer.succeed(moneyConfig.baseCurrency),
        ZLayer.succeed(usageConfig),
        ZLayer.succeed(marketDataClientIds),
        UsageRepository.layer,
        UsageLimitMiddleware.layer,
        ZLayer(ConcurrencyLimitMiddleware.make(usageConfig.maxHeavy)),
        portfolio,
        budget,
        accounting,
        budgetRepository.AttachmentRepository.layer,
        AttachmentService.layer(attachmentStorage),
        AttachmentRoutes.layer,
        budgetServices,
        budgetRepository.BankConnectionRepository.layer,
        BankConnectionService.layer(bankAccess),
        BankConnectionRoutes.layer,
        NotificationRepository.layer,
        NotificationService.layer(vapidPublicKey),
        ZLayer.derive[NotificationRoutes],
        ZLayer.derive[FeatureRoutes]
      )

  /**
    * `/me`, and the features when there is a database.
    */
  def api(
      moneyConfig: MoneyConfig,
      usageConfig: UsageConfig,
      vapidPublicKey: Option[VapidPublicKey],
      attachmentStorage: Option[AttachmentStorage],
      bankAccess: Option[BankAccess],
      database: Option[PostgresDatabase],
      marketDataClientIds: Option[Set[ClientId]]
  ): ZIO[Scope, Throwable, ApiDefinition] = database match {
    case Some(found) =>
      layer(
        moneyConfig,
        usageConfig,
        vapidPublicKey,
        attachmentStorage,
        bankAccess,
        marketDataClientIds
      ).build
        .provideSomeEnvironment[Scope](_.add(found))
        .map { built =>
          val features = built.get[FeatureRoutes]
          ApiDefinition(
            ProfileRoutes.api.scopes ++ FeatureRoutes.Scopes,
            auth => ProfileRoutes.api.routes(auth) ++ features.protectedBy(auth),
            Some(AttachmentRoutes.largeBodies)
          )
        }
    case None =>
      ZIO
        .logWarning(
          "Portfolio, budget and accounting are not served, because they need the database (PROOF_STORE=postgres)"
        )
        .as(ProfileRoutes.api)
  }

  private val portfolio: URLayer[PostgresDatabase & CurrencyCode, PortfolioRoutes] =
    ZLayer.makeSome[PostgresDatabase & CurrencyCode, PortfolioRoutes](
      portfolioServices,
      ZLayer.derive[PortfolioRoutes]
    )

  private val budget: URLayer[PostgresDatabase & CurrencyCode, BudgetRoutes] =
    ZLayer.makeSome[PostgresDatabase & CurrencyCode, BudgetRoutes](
      budgetServices,
      // For the loans in the calendar
      portfolioServices,
      ZLayer.derive[BudgetRoutes]
    )

  private val accounting: RLayer[PostgresDatabase & CurrencyCode, AccountingRoutes] =
    ZLayer.makeSome[PostgresDatabase & CurrencyCode, AccountingRoutes](
      AccountantRepository.layer,
      accountingServices,
      ZLayer.derive[AccountingRoutes]
    )

  // The tests of the services use these too

  def portfolioServices: URLayer[
    PostgresDatabase,
    PortfolioService & GoalService & NetWorthService & VentureService & PriceAlertService
  ] =
    ZLayer.makeSome[
      PostgresDatabase,
      PortfolioService & GoalService & NetWorthService & VentureService & PriceAlertService
    ](
      portfolioRepository.InvestmentAccountRepository.layer,
      portfolioRepository.MarketRepository.layer,
      portfolioRepository.ActivityRepository.layer,
      portfolioRepository.PortfolioPlanRepository.layer,
      portfolioRepository.BalanceSheetRepository.layer,
      portfolioRepository.VentureRepository.layer,
      portfolioRepository.PriceSourceRepository.layer,
      PortfolioService.layer,
      GoalService.layer,
      NetWorthService.layer,
      VentureService.layer,
      portfolioRepository.PriceAlertRepository.layer,
      PriceAlertService.layer
    )

  def budgetServices: URLayer[
    PostgresDatabase,
    MoneyService & BudgetPlanService & InsightService & MergeService & TransactionTemplateService
  ] =
    ZLayer
      .makeSome[
        PostgresDatabase,
        MoneyService & BudgetPlanService & InsightService & MergeService &
          TransactionTemplateService
      ](
        budgetRepository.BudgetAccountRepository.layer,
        budgetRepository.CatalogRepository.layer,
        budgetRepository.TransactionRepository.layer,
        budgetRepository.EntryRepository.layer,
        budgetRepository.BudgetPlanRepository.layer,
        budgetRepository.ImportRepository.layer,
        budgetRepository.MergeRepository.layer,
        budgetRepository.TransactionTemplateRepository.layer,
        BudgetDataLoader.layer,
        MoneyService.layer,
        BudgetPlanService.layer,
        InsightService.layer,
        MergeService.layer,
        TransactionTemplateService.layer
      )

  type AccountingServices =
    LedgerService & CatalogService & TradeService & BankingService & WorkflowService & CashService

  def accountingServices: RLayer[PostgresDatabase & CurrencyCode, AccountingServices] =
    ZLayer.makeSome[PostgresDatabase & CurrencyCode, AccountingServices](
      ZLayer.derive[PostingService],
      // With the accounts that automatic entries need, before anything can use it
      ZLayer.derive[LedgerService].tap(_.get.bootstrap),
      ZLayer.derive[CatalogService],
      ZLayer.derive[TradeService],
      ZLayer.derive[BankingService],
      ZLayer.derive[WorkflowService],
      ZLayer.derive[CashService]
    )

}
