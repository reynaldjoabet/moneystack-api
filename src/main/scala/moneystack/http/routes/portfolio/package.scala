package moneystack.http.routes.portfolio

import java.time.LocalDate

import zio.*
import zio.http.{Request, Response, Status}

import moneystack.http.error.PortfolioApiError
import moneystack.http.request.QueryReader
import moneystack.http.response.JsonResponse
import moneystack.http.response.ResponseEncoder
import moneystack.http.routes.HandlerSupport
import resourceserver.model.token.AccessTokenClaims
import moneystack.model.error.PortfolioError
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{InvestmentAccountId, NetWorthExclusions, Taxonomy}
import resourceserver.model.jose.Subject

private[portfolio] val portfolioHandlerSupport: HandlerSupport[PortfolioError] =
  HandlerSupport[PortfolioError](PortfolioApiError.of)

private[portfolio] def currency(
    req: Request,
    defaultCurrency: CurrencyCode
): IO[Response, CurrencyCode] =
  QueryReader.withDefault(req, "currency", defaultCurrency)(s => CurrencyCode.either(s.toUpperCase))

private[portfolio] def exclusions(req: Request): IO[Response, NetWorthExclusions] =
  QueryReader
    .repeated(req, "exclude")(NetWorthExclusions.parse)
    .map(NetWorthExclusions.all)

private[portfolio] def accountFilter(
    req: Request
): IO[Response, Option[List[InvestmentAccountId]]] =
  QueryReader
    .repeated(req, "account")(QueryReader.uuid("account id", InvestmentAccountId.assume))
    .map(ids => Option.when(ids.nonEmpty)(ids))

/**
  * A taxonomy in the path. One that isn't valid can't exist, so it is a 404.
  */
private[portfolio] def taxonomy(text: String): IO[Response, Taxonomy] =
  ZIO.fromEither(Taxonomy.either(text)).orElseFail(Response.status(Status.NotFound))

/**
  * A read over the account filter, a period and a currency.
  */
private[portfolio] def reportForPeriod[A: ResponseEncoder](
    req: Request,
    defaultCurrency: CurrencyCode
)(
    read: (Subject, Option[List[InvestmentAccountId]], LocalDate, LocalDate, CurrencyCode) => IO[
      PortfolioError,
      A
    ]
): ZIO[AccessTokenClaims, Response, Response] =
  portfolioHandlerSupport.withUser(user =>
    for {
      ids        <- accountFilter(req)
      (from, to) <- QueryReader.period(req)
      ccy        <- currency(req, defaultCurrency)
      out        <- read(user, ids, from, to, ccy)
               .mapBoth(portfolioHandlerSupport.errorResponse, JsonResponse.ok(_))
    } yield out
  )
