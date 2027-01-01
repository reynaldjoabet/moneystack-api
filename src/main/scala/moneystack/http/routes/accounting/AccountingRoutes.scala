package moneystack.http.routes.accounting

import zio.*
import zio.http.*

import moneystack.http.error.LedgerApiError
import moneystack.http.middleware.IdempotencyMiddleware
import moneystack.http.routes.RouteSupport
import moneystack.model.error.LedgerError
import moneystack.repository.accounting.AccountantRepository
import moneystack.service.accounting.*
import resourceserver.http.error.ApiError
import resourceserver.model.token.AccessTokenClaims

/**
  * Every route of the ledger, under `/accountant`. The ledger is that of the company and not of one
  * user, so nobody owns a row in it. Instead the user has to be one of its accountants: the scope
  * only says what the app may do.
  */
final class AccountingRoutes(
    accountants: AccountantRepository,
    ledger: LedgerService,
    catalog: CatalogService,
    trade: TradeService,
    banking: BankingService,
    workflow: WorkflowService,
    cash: CashService
) {

  private val onlyAccountants: ZIO[AccessTokenClaims, Response, Unit] =
    ZIO.serviceWithZIO[AccessTokenClaims](claims =>
      ZIO
        .fail(ApiError.Forbidden("You are not an accountant of this company").response)
        .unlessZIO(accountants.contains(claims.sub))
        .unit
    )

  private given CanEqual[Method, Method] = CanEqual.derived

  private val allRoutes: Routes[AccessTokenClaims, Response] =
    LedgerRoutes(ledger).routes ++ TradeRoutes(catalog, trade).routes ++
      BankingRoutes(banking).routes ++ WorkflowRoutes(workflow, cash).routes

  // Check current membership even when the request can be answered from a stored result.
  private def authorize(
      routes: Routes[AccessTokenClaims, Response]
  ): Routes[AccessTokenClaims, Response] =
    routes.transform(handler =>
      Handler.scoped[AccessTokenClaims](
        Handler.fromFunctionZIO[Request](request => onlyAccountants *> handler(request))
      )
    )

  val readRoutes: Routes[AccessTokenClaims, Response] =
    authorize(Routes.fromIterable(allRoutes.routes.filter(_.routePattern.method == Method.GET)))

  def writeRoutes(keys: IdempotencyMiddleware): Routes[AccessTokenClaims, Response] =
    authorize(
      keys.onceForAccounting(
        Routes.fromIterable(allRoutes.routes.filterNot(_.routePattern.method == Method.GET))
      )
    )

}

object AccountingRoutes {

  private[accounting] def support: RouteSupport[LedgerError] =
    RouteSupport[LedgerError](LedgerApiError.of)

}
