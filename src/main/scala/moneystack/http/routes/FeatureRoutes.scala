package moneystack.http.routes

import zio.http.{Response, Routes}

import moneystack.http.middleware.UsageLimitMiddleware
import moneystack.http.routes.accounting.AccountingRoutes
import moneystack.http.routes.budget.{AttachmentRoutes, BankConnectionRoutes, BudgetRoutes}
import moneystack.http.routes.notification.NotificationRoutes
import moneystack.http.routes.portfolio.PortfolioRoutes
import resourceserver.http.middleware.{AuthMiddleware, ConcurrencyLimitMiddleware}
import resourceserver.http.ApiRoutes
import resourceserver.model.{Scope, ScopeToken}
import resourceserver.model.token.AccessTokenClaims

/**
  * The features that keep their data in the database, and the scope that each one needs.
  */
final class FeatureRoutes(
    portfolio: PortfolioRoutes,
    budget: BudgetRoutes,
    attachments: AttachmentRoutes,
    bankConnections: BankConnectionRoutes,
    accounting: AccountingRoutes,
    notifications: NotificationRoutes,
    usageLimits: UsageLimitMiddleware,
    heavyLimit: ConcurrencyLimitMiddleware
) {

  import FeatureRoutes.*
  import usageLimits.{limitRequests, limitStorage}

  /**
    * For all users together, unlike the other two: a few users with much data could otherwise fill
    * the memory, each within their own limit.
    */
  private def limitHeavy(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] = routes @@ heavyLimit.limitConcurrency

  def protectedBy(authMiddleware: AuthMiddleware): ApiRoutes =
    authMiddleware.protect(Scope(PortfolioRead), Scope(PortfolioWrite))(
      limitRequests(limitStorage(portfolio.routes ++ limitHeavy(portfolio.heavyRoutes)))
    ) ++
      authMiddleware.protect(Scope(BudgetRead), Scope(BudgetWrite))(
        limitRequests(
          limitStorage(
            budget.routes ++ attachments.routes ++ bankConnections.readRoutes ++ limitHeavy(
              budget.heavyRoutes
            )
          )
        )
      ) ++
      authMiddleware.protectWithFreshCheck(Scope(BudgetWrite))(
        limitRequests(limitStorage(bankConnections.writeRoutes))
      ) ++
      authMiddleware.protect(Scope(AccountingRead), Scope(AccountingWrite))(
        limitRequests(accounting.routes)
      ) ++
      authMiddleware.protect(Scope(NotificationsRead), Scope(NotificationsWrite))(
        limitRequests(notifications.routes)
      ) ++
      // Prices and rates change what every user sees, so the scope to write one's own data is not enough
      authMiddleware.protectWithFreshCheck(Scope(MarketDataWrite))(
        limitRequests(portfolio.sharedRoutes ++ budget.sharedRoutes)
      )

}

object FeatureRoutes {

  private[http] val PortfolioRead = ScopeToken("portfolio:read")
  private val PortfolioWrite      = ScopeToken("portfolio:write")
  private val BudgetRead          = ScopeToken("budget:read")
  private val BudgetWrite         = ScopeToken("budget:write")
  private val AccountingRead      = ScopeToken("accounting:read")
  private val AccountingWrite     = ScopeToken("accounting:write")
  private val NotificationsRead   = ScopeToken("notifications:read")
  private val NotificationsWrite  = ScopeToken("notifications:write")
  private val MarketDataWrite     = ScopeToken("market-data:write")

  /**
    * For the metadata.
    */
  val Scopes: List[ScopeToken] = List(
    PortfolioRead,
    PortfolioWrite,
    BudgetRead,
    BudgetWrite,
    AccountingRead,
    AccountingWrite,
    NotificationsRead,
    NotificationsWrite,
    MarketDataWrite
  )

}
