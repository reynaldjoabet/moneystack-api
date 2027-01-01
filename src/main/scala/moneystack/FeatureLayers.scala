package moneystack

import zio.*

import moneystack.attachments.AttachmentStorage
import moneystack.config.{MoneyConfig, UsageConfig}
import moneystack.http.middleware.{IdempotencyMiddleware, UsageLimitMiddleware}
import moneystack.http.routes.accounting.AccountingRoutes
import moneystack.http.routes.budget.{AttachmentRoutes, BankConnectionRoutes, BudgetRoutes}
import moneystack.http.routes.notification.NotificationRoutes
import moneystack.http.routes.portfolio.PortfolioRoutes
import moneystack.http.routes.userdata.UserDataRoutes
import moneystack.http.routes.FeatureRoutes
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.VapidPublicKey
import moneystack.repository.{
  RequestKeyRepository,
  UsageRepository,
  UserDatabase,
  UserDeletionRepository
}
import moneystack.repository.accounting.AccountantRepository
import moneystack.repository.budget as budgetRepository
import moneystack.repository.notification.NotificationRepository
import moneystack.repository.portfolio as portfolioRepository
import moneystack.service.accounting.*
import moneystack.service.budget.{
  AttachmentService,
  BankConnectionService,
  BankTokenCipher,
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
import moneystack.service.userdata.UserDeletionService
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
      "portfolio.heavy_storage_drift",
      // This migration has no table
      "budget.bank_connections_setup_idx",
      "request_keys",
      "user_deletions"
    )

  /**
    * Fails when a migration is missing, or when the books are kept in another currency.
    */
  def layer(
      moneyConfig: MoneyConfig,
      usageConfig: UsageConfig,
      vapidPublicKey: Option[VapidPublicKey],
      attachmentStorage: Option[AttachmentStorage],
      bankTokenCipher: Option[BankTokenCipher],
      marketDataClientIds: Option[Set[ClientId]]
  ): RLayer[PostgresDatabase, FeatureRoutes] =
    ZLayer(
      ZIO.serviceWithZIO[PostgresDatabase](database =>
        database.requireTables(NeededTables) *> UserDatabase.requirePolicies(database)
      )
    ) >>>
      ZLayer.makeSome[PostgresDatabase, FeatureRoutes](
        ZLayer.succeed(moneyConfig.baseCurrency),
        ZLayer.succeed(usageConfig),
        ZLayer.succeed(marketDataClientIds),
        UserDatabase.layer,
        UsageRepository.layer,
        UsageLimitMiddleware.layer,
        RequestKeyRepository.layer,
        IdempotencyMiddleware.layer,
        UserDeletionRepository.layer,
        UserDeletionService.layer,
        ZLayer.derive[UserDataRoutes],
        ZLayer(ConcurrencyLimitMiddleware.make(usageConfig.maxHeavy)),
        portfolio,
        budget,
        accounting,
        budgetRepository.AttachmentRepository.layer,
        AttachmentService.layer(attachmentStorage),
        AttachmentRoutes.layer,
        budgetRepository.BankConnectionRepository.layer,
        BankConnectionService.layer(bankTokenCipher),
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
      bankTokenCipher: Option[BankTokenCipher],
      database: Option[PostgresDatabase],
      marketDataClientIds: Option[Set[ClientId]]
  ): ZIO[Scope, Throwable, ApiDefinition] = database match {
    case Some(found) =>
      layer(
        moneyConfig,
        usageConfig,
        vapidPublicKey,
        attachmentStorage,
        bankTokenCipher,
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

  private val portfolio: URLayer[UserDatabase & CurrencyCode, PortfolioRoutes] =
    ZLayer.makeSome[UserDatabase & CurrencyCode, PortfolioRoutes](
      portfolioServices,
      ZLayer.derive[PortfolioRoutes]
    )

  private val budget: URLayer[UserDatabase & CurrencyCode, BudgetRoutes] =
    ZLayer.makeSome[UserDatabase & CurrencyCode, BudgetRoutes](
      budgetServices,
      // For the loans in the calendar
      portfolioServices,
      ZLayer.derive[BudgetRoutes]
    )

  private val accounting: RLayer[UserDatabase & CurrencyCode, AccountingRoutes] =
    ZLayer.makeSome[UserDatabase & CurrencyCode, AccountingRoutes](
      AccountantRepository.layer,
      accountingServices,
      ZLayer.derive[AccountingRoutes]
    )

  // The tests of the services use these too

  def portfolioServices: URLayer[
    UserDatabase,
    PortfolioService & GoalService & NetWorthService & VentureService & PriceAlertService
  ] =
    ZLayer.makeSome[
      UserDatabase,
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
    UserDatabase,
    MoneyService & BudgetPlanService & InsightService & MergeService & TransactionTemplateService
  ] =
    ZLayer
      .makeSome[
        UserDatabase,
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

  def accountingServices: RLayer[UserDatabase & CurrencyCode, AccountingServices] =
    ZLayer.makeSome[UserDatabase & CurrencyCode, AccountingServices](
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
