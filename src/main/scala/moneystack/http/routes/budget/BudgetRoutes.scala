package moneystack.http.routes.budget

import zio.http.{Response, Routes}

import moneystack.model.money.CurrencyCode
import moneystack.service.budget.*
import moneystack.service.portfolio.NetWorthService
import resourceserver.model.token.AccessTokenClaims

/**
  * The caller's budget under `/budget`; accounts that others shared, and the caller accepted, are
  * readable but only their owners write.
  */
final class BudgetRoutes(
    defaultCurrency: CurrencyCode,
    money: MoneyService,
    plans: BudgetPlanService,
    insights: InsightService,
    netWorth: NetWorthService,
    merges: MergeService,
    templates: TransactionTemplateService
) {

  private val helpers      = BudgetRouteHelpers(defaultCurrency, netWorth)
  private val accounts     = BudgetAccountRoutes(helpers, money, merges, templates)
  private val transactions = BudgetTransactionRoutes(helpers, money)
  private val planning     = BudgetPlanRoutes(helpers, plans)
  private val insight      = BudgetInsightRoutes(helpers, plans, insights)

  /**
    * The rates that the amounts of every user are converted with, so not for users.
    */
  val sharedRoutes: Routes[AccessTokenClaims, Response] = accounts.sharedRoutes

  /**
    * What loads a large part of the user's transactions into memory or calculates for long, so the
    * server works on only a few of these at once for all users together.
    */
  val heavyRoutes: Routes[AccessTokenClaims, Response] =
    transactions.heavyRoutes ++ planning.heavyRoutes ++ insight.heavyRoutes

  /**
    * The others, without `heavyRoutes` and `sharedRoutes`.
    */
  val routes: Routes[AccessTokenClaims, Response] =
    accounts.routes ++ transactions.routes ++ planning.routes ++ insight.routes

}
