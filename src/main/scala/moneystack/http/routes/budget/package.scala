package moneystack.http.routes.budget

import java.time.LocalDate

import zio.*
import zio.http.{Request, Response}

import moneystack.http.error.BudgetApiError
import moneystack.http.request.QueryReader
import moneystack.http.request.QueryReader.badRequest
import moneystack.http.response.JsonResponse
import moneystack.http.response.ResponseEncoder
import moneystack.http.routes.{FeatureRoutes, UserRequestHandler}
import moneystack.http.routes.UserRequestHandler.Handled
import moneystack.model.budget.{BudgetAccountId, CalendarLoanPayment}
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.model.Period
import moneystack.service.portfolio.NetWorthService
import resourceserver.http.error.ApiError
import resourceserver.model.error.AuthError
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims
import resourceserver.model.OAuthScope

private val PortfolioScope = OAuthScope(FeatureRoutes.PortfolioRead)

private[budget] val budgetUserRequestHandler: UserRequestHandler[BudgetError] =
  UserRequestHandler[BudgetError](BudgetApiError.of)

private[budget] def currency(
    req: Request,
    defaultCurrency: CurrencyCode
): IO[Response, CurrencyCode] =
  QueryReader.withDefault(req, "currency", defaultCurrency)(s => CurrencyCode.either(s.toUpperCase))

private[budget] def budgetAccountFilter(req: Request): IO[Response, Option[List[BudgetAccountId]]] =
  QueryReader
    .repeated(req, "account")(QueryReader.uuid("account id", BudgetAccountId.assume))
    .map(budgetAccountIds => Option.when(budgetAccountIds.nonEmpty)(budgetAccountIds))

/**
  * Period, currency and account filter, the arguments most insight routes share.
  */
private[budget] def reportFilters(
    req: Request,
    defaultCurrency: CurrencyCode,
    withAccountFilter: Boolean
): IO[Response, (Period, CurrencyCode, Option[List[BudgetAccountId]])] =
  for {
    budgetAccountIds <- if (withAccountFilter) budgetAccountFilter(req) else ZIO.none
    (from, to)       <- QueryReader.period(req)
    _                <- ZIO.fail(badRequest("from must not be after to")).when(from.isAfter(to))
    ccy              <- currency(req, defaultCurrency)
  } yield (Period(from, to), ccy, budgetAccountIds)

private[budget] def optionalBoolean(req: Request, name: String): IO[Response, Boolean] =
  QueryReader.withDefault(req, name, false)(QueryReader.boolean)

private[budget] def optionalInt(req: Request, name: String, default: Int): IO[Response, Int] =
  QueryReader.withDefault(req, name, default)(QueryReader.int)

/**
  * The payments of the user's loans when the request has `loans=true`. They are in the portfolio,
  * so the token needs the scope to read that too.
  */
private[budget] def withLoans(req: Request, netWorth: NetWorthService)(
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
            .AuthFailed(AuthError.InsufficientScope(PortfolioScope))
            .response
        )
        .when(loans && !claims.scope.exists(_.includes(PortfolioScope))) *>
        budgetUserRequestHandler.withUser(user =>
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
private[budget] def insight[A: ResponseEncoder](
    req: Request,
    defaultCurrency: CurrencyCode,
    withAccountFilter: Boolean = true
)(
    report: (Subject, Period, CurrencyCode, Option[List[BudgetAccountId]]) => IO[BudgetError, A]
): Handled =
  budgetUserRequestHandler.withUser(user =>
    reportFilters(req, defaultCurrency, withAccountFilter).flatMap(
      (period, ccy, budgetAccountIds) =>
        report(user, period, ccy, budgetAccountIds)
          .mapBoth(budgetUserRequestHandler.errorResponse, JsonResponse.ok(_))
    )
  )
