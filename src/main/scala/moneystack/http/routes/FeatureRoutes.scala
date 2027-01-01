package moneystack.http.routes

import java.util.concurrent.TimeUnit.MINUTES

import zio.*
import zio.http.{Handler, Request, Response, Routes}

import moneystack.http.middleware.{IdempotencyMiddleware, UsageLimitMiddleware}
import moneystack.http.routes.accounting.AccountingRoutes
import moneystack.http.routes.budget.{AttachmentRoutes, BankConnectionRoutes, BudgetRoutes}
import moneystack.http.routes.notification.NotificationRoutes
import moneystack.http.routes.portfolio.PortfolioRoutes
import moneystack.http.routes.userdata.UserDataRoutes
import resourceserver.http.error.ApiError
import resourceserver.http.middleware.{AuthMiddleware, ConcurrencyLimitMiddleware}
import resourceserver.http.ApiRoutes
import resourceserver.model.{ClientId, NonNegativeDuration, OAuthScope, ScopeToken}
import resourceserver.model.token.{AccessTokenClaims, AuthenticationRequirements}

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
    userData: UserDataRoutes,
    usageLimits: UsageLimitMiddleware,
    idempotency: IdempotencyMiddleware,
    heavyLimit: ConcurrencyLimitMiddleware,
    marketDataClientIds: Option[Set[ClientId]]
) {

  import FeatureRoutes.*
  import idempotency.{once, refuseKeys}
  import usageLimits.{limitRequests, limitStorage}

  /**
    * For all users together, unlike the other two: a few users with much data could otherwise fill
    * the memory, each within their own limit.
    */
  private def limitHeavy(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] = routes @@ heavyLimit.limitConcurrency

  /**
    * Defense-in-depth when `MARKET_DATA_CLIENT_IDS` is configured: even if a Keycloak scope is
    * misconfigured on a user-facing app, only allowlisted OAuth clients can write shared market
    * data.
    */
  private def restrictMarketDataClients(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] =
    marketDataClientIds match {
      case None          => routes
      case Some(allowed) =>
        routes.transform(handler =>
          Handler.scoped[AccessTokenClaims](
            Handler.fromFunctionZIO[Request](request =>
              ZIO.serviceWithZIO[AccessTokenClaims](claims =>
                if (allowed.contains(claims.clientId)) handler(request)
                else
                  ZIO.fail(
                    ApiError
                      .Forbidden("This client is not allowed to change shared market data")
                      .response
                  )
              )
            )
          )
        )
    }

  private def budgetAccess(auth: AuthMiddleware)(
      requestKeys: Routes[AccessTokenClaims, Response] => Routes[AccessTokenClaims, Response]
  )(routes: Routes[AccessTokenClaims, Response]): ApiRoutes =
    auth.protect(OAuthScope(BudgetRead), OAuthScope(BudgetWrite))(
      limitRequests(requestKeys(limitStorage(routes)))
    )

  private def bankWrite(auth: AuthMiddleware)(
      routes: Routes[AccessTokenClaims, Response]
  ): ApiRoutes =
    auth.protectWithFreshCheck(OAuthScope(BudgetWrite))(
      limitRequests(once(limitStorage(routes)))
    )

  def protectedBy(authMiddleware: AuthMiddleware): ApiRoutes =
    authMiddleware.protect(OAuthScope(PortfolioRead), OAuthScope(PortfolioWrite))(
      limitRequests(
        once(limitStorage(portfolio.routes ++ limitHeavy(portfolio.heavyRoutes)))
      )
    ) ++
      budgetAccess(authMiddleware)(once)(
        budget.routes ++ attachments.routes ++ bankConnections.readRoutes ++ limitHeavy(
          budget.heavyRoutes
        )
      ) ++
      budgetAccess(authMiddleware)(refuseKeys)(attachments.uploads)
        .withRequestTimeout(95.seconds) ++
      budgetAccess(authMiddleware)(refuseKeys)(attachments.downloads)
        .withRequestTimeout(45.seconds) ++
      bankWrite(authMiddleware)(bankConnections.writeRoutes) ++
      authMiddleware.protect(OAuthScope(AccountingRead))(
        limitRequests(accounting.readRoutes)
      ) ++
      authMiddleware.protectWithFreshCheck(OAuthScope(AccountingWrite))(
        limitRequests(accounting.writeRoutes(idempotency))
      ) ++
      authMiddleware.protect(OAuthScope(NotificationsRead), OAuthScope(NotificationsWrite))(
        limitRequests(once(notifications.routes))
      ) ++
      authMiddleware.protectWithFreshCheck(OAuthScope(NotificationsWrite))(
        limitRequests(once(notifications.sensitiveWriteRoutes))
      ) ++
      // The user must have just logged in: a token that was stolen shouldn't be enough to lose everything
      authMiddleware.protectWithFreshCheck(
        OAuthScope(UserDataDelete),
        AuthenticationRequirements(NonNegativeDuration(5, MINUTES))
      )(limitRequests(userData.deletion)) ++
      authMiddleware.protect(OAuthScope(UserDataDelete))(limitRequests(userData.progress)) ++
      // Prices and rates change what every user sees, so the scope to write one's own data is not enough
      authMiddleware.protectWithFreshCheck(OAuthScope(MarketDataWrite))(
        limitRequests(
          restrictMarketDataClients(once(portfolio.sharedRoutes ++ budget.sharedRoutes))
        )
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
  private val UserDataDelete      = ScopeToken("user-data:delete")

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
    MarketDataWrite,
    UserDataDelete
  )

}
