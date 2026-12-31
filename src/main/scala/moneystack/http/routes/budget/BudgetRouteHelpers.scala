package moneystack.http.routes.budget

import java.time.LocalDate

import zio.*
import zio.http.{Request, Response}
import zio.json.JsonEncoder

import moneystack.http.error.BudgetApiError
import moneystack.http.request.QueryReader
import moneystack.http.request.QueryReader.badRequest
import moneystack.http.routes.{FeatureRoutes, RouteSupport}
import moneystack.http.routes.RouteSupport.Handled
import moneystack.http.JsonBody
import moneystack.model.budget.{BudgetAccountId, CalendarLoanPayment}
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.model.Period
import moneystack.service.portfolio.NetWorthService
import resourceserver.http.error.ApiError
import resourceserver.model.error.AuthError
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims
import resourceserver.model.Scope as TokenScope

/**
  * Query-parameter parsing and response helpers shared by the budget sub-routes.
  */
private[budget] final class BudgetRouteHelpers(
    defaultCurrency: CurrencyCode,
    netWorth: NetWorthService
) {

  val support: RouteSupport[BudgetError] = RouteSupport[BudgetError](BudgetApiError.of)
  import support.*

  def currency(req: Request): IO[Response, CurrencyCode] =
    QueryReader.withDefault(req, "currency", defaultCurrency)(s =>
      CurrencyCode.either(s.toUpperCase)
    )

  def budgetAccountFilter(req: Request): IO[Response, Option[List[BudgetAccountId]]] =
    QueryReader
      .repeated(req, "account")(QueryReader.uuid("account id", BudgetAccountId.assume))
      .map(budgetAccountIds => Option.when(budgetAccountIds.nonEmpty)(budgetAccountIds))

  /**
    * Period, currency and account filter, the arguments most insight routes share.
    */
  def reportFilters(
      req: Request,
      withAccountFilter: Boolean
  ): IO[Response, (Period, CurrencyCode, Option[List[BudgetAccountId]])] =
    for {
      budgetAccountIds <- if (withAccountFilter) budgetAccountFilter(req) else ZIO.none
      (from, to)       <- QueryReader.period(req)
      _                <- ZIO.fail(badRequest("from must not be after to")).when(from.isAfter(to))
      ccy              <- currency(req)
    } yield (Period(from, to), ccy, budgetAccountIds)

  def optionalBoolean(req: Request, name: String): IO[Response, Boolean] =
    QueryReader.withDefault(req, name, false)(QueryReader.boolean)

  def optionalInt(req: Request, name: String, default: Int): IO[Response, Int] =
    QueryReader.withDefault(req, name, default)(QueryReader.int)

  /**
    * The payments of the user's loans when the request has `loans=true`. They are in the portfolio,
    * so the token needs the scope to read that too.
    */
  def withLoans(req: Request)(
      work: (Subject, (LocalDate, LocalDate) => UIO[Option[List[CalendarLoanPayment]]]) => IO[
        Response,
        Response
      ]
  ): Handled =
    ZIO.serviceWithZIO[AccessTokenClaims](claims =>
      optionalBoolean(req, "loans").flatMap { loans =>
        ZIO
          .fail(
            ApiError
              .AuthFailed(AuthError.InsufficientScope(BudgetRouteHelpers.PortfolioScope))
              .response
          )
          .when(loans && !claims.scope.exists(_.includes(BudgetRouteHelpers.PortfolioScope))) *>
          withUser(user =>
            work(
              user,
              (from, until) =>
                ZIO.when(loans)(
                  netWorth
                    .upcomingPayments(user, from, until)
                    .map(_.map(CalendarLoanPayment.of))
                )
            )
          )
      }
    )

  /**
    * An insight over [[reportFilters]], answered as JSON.
    */
  def insight[A: JsonEncoder](req: Request, withAccountFilter: Boolean = true)(
      report: (Subject, Period, CurrencyCode, Option[List[BudgetAccountId]]) => IO[BudgetError, A]
  ): Handled =
    withUser(user =>
      reportFilters(req, withAccountFilter).flatMap((period, ccy, budgetAccountIds) =>
        report(user, period, ccy, budgetAccountIds).mapBoth(errorResponse, JsonBody.ok(_))
      )
    )

}

private[budget] object BudgetRouteHelpers {
  private val PortfolioScope = TokenScope(FeatureRoutes.PortfolioRead)
}
