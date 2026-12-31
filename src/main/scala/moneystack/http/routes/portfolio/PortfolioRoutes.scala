package moneystack.http.routes.portfolio

import zio.http.{Response, Routes}

import moneystack.model.money.CurrencyCode
import moneystack.service.portfolio.*
import resourceserver.model.token.AccessTokenClaims

/**
  * The caller's own portfolio under `/portfolio`: every read and write is scoped to the
  * authenticated user. All users share FX rates, and assets with their prices and categories, but
  * the assets that a user adds are only theirs.
  */
final class PortfolioRoutes(
    defaultCurrency: CurrencyCode,
    portfolio: PortfolioService,
    planning: GoalService,
    netWorth: NetWorthService,
    ventures: VentureService,
    priceAlerts: PriceAlertService
) {

  private val helpers      = PortfolioRouteHelpers(defaultCurrency)
  private val market       = PortfolioMarketRoutes(helpers, portfolio, priceAlerts)
  private val activities   = PortfolioActivityRoutes(helpers, portfolio)
  private val balanceSheet = PortfolioBalanceSheetRoutes(helpers, planning, netWorth, ventures)

  /**
    * What the portfolios of every user are valued and sorted with, so not for users.
    */
  val sharedRoutes: Routes[AccessTokenClaims, Response] = market.sharedRoutes

  /**
    * What loads all activities of an account or of the user into memory, also to check a change, so
    * the server works on only a few of these at once for all users together.
    */
  val heavyRoutes: Routes[AccessTokenClaims, Response] =
    activities.heavyRoutes ++ balanceSheet.heavyRoutes

  /**
    * The others, without `heavyRoutes` and `sharedRoutes`.
    */
  val routes: Routes[AccessTokenClaims, Response] =
    market.routes ++ activities.routes ++ balanceSheet.routes

}
