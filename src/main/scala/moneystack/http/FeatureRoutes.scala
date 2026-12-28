package moneystack.http

import moneystack.http.accounting.AccountingRoutes
import moneystack.http.budget.BudgetRoutes
import moneystack.http.portfolio.PortfolioRoutes
import resourceserver.http.middleware.AuthMiddleware
import resourceserver.http.ApiRoutes
import resourceserver.model.{Scope, ScopeToken}

/**
  * The features that keep their data in the database, and the scope that each one needs.
  */
final class FeatureRoutes(
    portfolio: PortfolioRoutes,
    budget: BudgetRoutes,
    accounting: AccountingRoutes
) {

  import FeatureRoutes.*

  def protectedBy(authMiddleware: AuthMiddleware): ApiRoutes =
    authMiddleware.protect(Scope(PortfolioRead), Scope(PortfolioWrite))(portfolio.routes) ++
      authMiddleware.protect(Scope(BudgetRead), Scope(BudgetWrite))(budget.routes) ++
      authMiddleware.protect(Scope(AccountingRead), Scope(AccountingWrite))(accounting.routes) ++
      // Prices and rates change what every user sees, so the scope to write one's own data is not enough
      authMiddleware.protect(Scope(MarketDataWrite))(portfolio.sharedRoutes ++ budget.sharedRoutes)

}

object FeatureRoutes {

  private val PortfolioRead   = ScopeToken("portfolio:read")
  private val PortfolioWrite  = ScopeToken("portfolio:write")
  private val BudgetRead      = ScopeToken("budget:read")
  private val BudgetWrite     = ScopeToken("budget:write")
  private val AccountingRead  = ScopeToken("accounting:read")
  private val AccountingWrite = ScopeToken("accounting:write")
  private val MarketDataWrite = ScopeToken("market-data:write")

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
    MarketDataWrite
  )

}
