package moneystack.http.routes.portfolio

import java.time.LocalDate

import zio.*
import zio.http.{Request, Response, Status}
import zio.json.JsonEncoder

import moneystack.http.error.PortfolioApiError
import moneystack.http.request.portfolio.NetWorthExclusions
import moneystack.http.request.QueryReader
import moneystack.http.routes.RouteSupport
import moneystack.http.routes.RouteSupport.Handled
import moneystack.http.JsonBody
import moneystack.model.error.PortfolioError
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.{InvestmentAccountId, Taxonomy}
import resourceserver.model.jose.Subject

/**
  * Query-parameter parsing and response helpers shared by the portfolio sub-routes.
  */
private[portfolio] final class PortfolioRouteHelpers(defaultCurrency: CurrencyCode) {

  val support: RouteSupport[PortfolioError] = RouteSupport[PortfolioError](PortfolioApiError.of)
  import support.*

  def currency(req: Request): IO[Response, CurrencyCode] =
    QueryReader.withDefault(req, "currency", defaultCurrency)(s =>
      CurrencyCode.either(s.toUpperCase)
    )

  def exclusions(req: Request): IO[Response, NetWorthExclusions] =
    QueryReader
      .repeated(req, "exclude")(NetWorthExclusions.parse)
      .map(NetWorthExclusions.all)

  def accountFilter(req: Request): IO[Response, Option[List[InvestmentAccountId]]] =
    QueryReader
      .repeated(req, "account")(QueryReader.uuid("account id", InvestmentAccountId.assume))
      .map(ids => Option.when(ids.nonEmpty)(ids))

  /**
    * A taxonomy in the path. One that isn't valid can't exist, so it is a 404.
    */
  def taxonomy(text: String): IO[Response, Taxonomy] =
    ZIO.fromEither(Taxonomy.either(text)).orElseFail(Response.status(Status.NotFound))

  /**
    * A read over the account filter, a period and a currency.
    */
  def reportForPeriod[A: JsonEncoder](req: Request)(
      read: (Subject, Option[List[InvestmentAccountId]], LocalDate, LocalDate, CurrencyCode) => IO[
        PortfolioError,
        A
      ]
  ): Handled =
    withUser(user =>
      for {
        ids        <- accountFilter(req)
        (from, to) <- QueryReader.period(req)
        ccy        <- currency(req)
        out        <- read(user, ids, from, to, ccy).mapBoth(errorResponse, JsonBody.ok(_))
      } yield out
    )

}
