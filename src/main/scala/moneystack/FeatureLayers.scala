package moneystack

import zio.*

import moneystack.attachments.AttachmentStorage
import moneystack.config.ApplicationConfig.{MoneyConfig, UsageConfig}
import moneystack.http.accounting.AccountingRoutes
import moneystack.http.budget.{AttachmentRoutes, BankConnectionRoutes, BudgetRoutes}
import moneystack.http.middleware.UsageLimitMiddleware
import moneystack.http.notification.NotificationRoutes
import moneystack.http.portfolio.PortfolioRoutes
import moneystack.http.FeatureRoutes
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.VapidPublicKey
import moneystack.repository.accounting.AccountantRepository
import moneystack.repository.budget as budgetRepository
import moneystack.repository.notification.NotificationRepository
import moneystack.repository.portfolio as portfolioRepository
import moneystack.repository.usage.UsageRepository
import moneystack.service.accounting.*
import moneystack.service.budget.{
  AttachmentService,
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
import resourceserver.http.middleware.RequestLimitMiddleware
import resourceserver.http.profile.ProfileRoutes
import resourceserver.http.ApiDefinition
import resourceserver.infra.CommonDatabase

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
      "budget.bank_connections"
    )

  /**
    * Fails when a migration is missing, or when the books are kept in another currency.
    */
  def layer(
      moneyConfig: MoneyConfig,
      usageConfig: UsageConfig,
      vapidPublicKey: Option[VapidPublicKey],
      attachmentStorage: Option[AttachmentStorage],
      bankAccess: Option[BankConnectionService.BankAccess]
  ): RLayer[CommonDatabase, FeatureRoutes] =
    ZLayer(ZIO.serviceWithZIO[CommonDatabase](_.requireTables(NeededTables))) >>>
      ZLayer.makeSome[CommonDatabase, FeatureRoutes](
        ZLayer.succeed(moneyConfig.baseCurrency),
        ZLayer.succeed(usageConfig),
        UsageRepository.layer,
        UsageLimitMiddleware.layer,
        ZLayer(RequestLimitMiddleware.make(usageConfig.maxHeavy)),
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
    * `/me`, and the features when there is a database. Until the scope closes, everything that is
    * started after this, such as the server and its requests, has the [[MicrosecondClock]].
    */
  def api(
      moneyConfig: MoneyConfig,
      usageConfig: UsageConfig,
      vapidPublicKey: Option[VapidPublicKey],
      attachmentStorage: Option[AttachmentStorage],
      bankAccess: Option[BankConnectionService.BankAccess],
      database: Option[CommonDatabase]
  ): ZIO[Scope, Throwable, ApiDefinition] = MicrosecondClock.scoped *> (database match {
    case Some(found) =>
      layer(moneyConfig, usageConfig, vapidPublicKey, attachmentStorage, bankAccess).build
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
  })

  private val portfolio: URLayer[CommonDatabase & CurrencyCode, PortfolioRoutes] =
    ZLayer.makeSome[CommonDatabase & CurrencyCode, PortfolioRoutes](
      portfolioServices,
      ZLayer.derive[PortfolioRoutes]
    )

  private val budget: URLayer[CommonDatabase & CurrencyCode, BudgetRoutes] =
    ZLayer.makeSome[CommonDatabase & CurrencyCode, BudgetRoutes](
      budgetServices,
      // For the loans in the calendar
      portfolioServices,
      ZLayer.derive[BudgetRoutes]
    )

  private val accounting: RLayer[CommonDatabase & CurrencyCode, AccountingRoutes] =
    ZLayer.makeSome[CommonDatabase & CurrencyCode, AccountingRoutes](
      AccountantRepository.layer,
      accountingServices,
      ZLayer.derive[AccountingRoutes]
    )

  // The tests of the services use these too

  def portfolioServices: URLayer[
    CommonDatabase,
    PortfolioService & GoalService & NetWorthService & VentureService & PriceAlertService
  ] =
    ZLayer.makeSome[
      CommonDatabase,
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
    CommonDatabase,
    MoneyService & BudgetPlanService & InsightService & MergeService & TransactionTemplateService
  ] =
    ZLayer
      .makeSome[
        CommonDatabase,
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

  def accountingServices: RLayer[CommonDatabase & CurrencyCode, AccountingServices] =
    ZLayer.makeSome[CommonDatabase & CurrencyCode, AccountingServices](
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
