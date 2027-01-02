package moneystack.http.routes.portfolio

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.portfolio.{given, *}
import moneystack.http.request.QueryReader
import moneystack.http.response.portfolio.given
import moneystack.http.response.JsonResponse
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.service.portfolio.PortfolioService
import resourceserver.model.token.AccessTokenClaims

/**
  * Portfolio activities, CSV import, valuation read models, allocation targets/rebalancing, and
  * contribution limits.
  */
private[portfolio] final class PortfolioActivityRoutes(
    defaultCurrency: CurrencyCode,
    portfolio: PortfolioService
) {

  import portfolioHandlerSupport.*

  private val activityList = Routes(
    Method.GET / "portfolio" / "activities" -> handler((req: Request) =>
      withUser(user =>
        for {
          ids        <- accountFilter(req)
          (from, to) <- QueryReader.period(req)
          limit      <- QueryReader.limit(req)
          activities <-
            portfolio.activities(user, ids.flatMap(_.headOption), from, to, limit)
        } yield JsonResponse.ok(activities)
      )
    )
  )

  private val targets = Routes(
    Method.PUT / "portfolio" / "targets" / string("taxonomy") -> handler(
      (taxonomyText: String, req: Request) =>
        taxonomy(taxonomyText).flatMap(taxonomy =>
          withJsonBody[SetCategoryWeightsRequest, List[AllocationTarget]](req)((user, body) =>
            portfolio.setTargets(
              user,
              taxonomy,
              body.allocations
            )
          )
        )
    )
  )

  private val limits = Routes(
    Method.POST / "portfolio" / "limits" -> handler((req: Request) =>
      withJsonBody[CreateLimitRequest, ContributionLimit](req, Status.Created)(
        (user, createLimitRequest) =>
          portfolio.createLimit(user, createLimitRequest.toNewContributionLimit)
      )
    ),
    Method.DELETE / "portfolio" / "limits" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => portfolio.deleteLimit(user, LimitId.assume(id)))
    )
  )

  private val activityChanges = Routes(
    Method.POST / "portfolio" / "activities" -> handler((req: Request) =>
      withJsonBody[SaveActivityRequest, Activity](req, Status.Created)(
        (user, saveActivityRequest) =>
          portfolio.addActivity(user, saveActivityRequest.toSaveActivity)
      )
    ),
    Method.PUT / "portfolio" / "activities" / uuid("id") -> handler((id: UUID, req: Request) =>
      withJsonBody[SaveActivityRequest, Activity](req)((user, saveActivityRequest) =>
        portfolio.updateActivity(user, ActivityId.assume(id), saveActivityRequest.toSaveActivity)
      )
    ),
    Method.DELETE / "portfolio" / "activities" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => portfolio.deleteActivity(user, ActivityId.assume(id)))
    )
  )

  private val readModels = Routes(
    Method.GET / "portfolio" / "holdings" -> handler((req: Request) =>
      withUser(user =>
        for {
          ids <- accountFilter(req)
          day <- QueryReader.asOf(req)
          ccy <- currency(req, defaultCurrency)
          out <- portfolio.holdings(user, ids, day, ccy).mapBoth(errorResponse, JsonResponse.ok(_))
        } yield out
      )
    ),
    Method.GET / "portfolio" / "history" -> handler((req: Request) =>
      reportForPeriod(req, defaultCurrency)(portfolio.history)
    ),
    Method.GET / "portfolio" / "performance" -> handler((req: Request) =>
      reportForPeriod(req, defaultCurrency)(portfolio.performance)
    ),
    Method.GET / "portfolio" / "income" -> handler((req: Request) =>
      reportForPeriod(req, defaultCurrency)(portfolio.income)
    ),
    Method.GET / "portfolio" / "realized" -> handler((req: Request) =>
      reportForPeriod(req, defaultCurrency)(portfolio.realized)
    ),
    Method.GET / "portfolio" / "allocation" -> handler((req: Request) =>
      withUser(user =>
        for {
          taxonomyText <-
            QueryReader.withDefault(req, "taxonomy", Analytics.AssetKindTaxonomy)(QueryReader.text)
          day <- QueryReader.asOf(req)
          ccy <- currency(req, defaultCurrency)
          out <- portfolio
                   .allocation(user, taxonomyText, day, ccy)
                   .mapBoth(errorResponse, JsonResponse.ok(_))
        } yield out
      )
    )
  )

  val routes: Routes[AccessTokenClaims, Response] = activityList ++ targets ++ limits

  val heavyRoutes: Routes[AccessTokenClaims, Response] = activityChanges ++ readModels ++ Routes(
    Method.POST / "portfolio" / "accounts" / uuid("id") / "import" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          for {
            dry <- QueryReader.withDefault(req, "dryRun", false)(QueryReader.boolean)
            csv <- readTextBody(req)
            out <- portfolio
                     .importCsv(user, InvestmentAccountId.assume(id), csv, dry)
                     .mapBoth(errorResponse, JsonResponse.ok(_))
          } yield out
        )
    ),
    Method.GET / "portfolio" / "targets" / string("taxonomy") / "drift" -> handler(
      (taxonomyText: String, req: Request) =>
        withUser(user =>
          for {
            taxonomy <- taxonomy(taxonomyText)
            day      <- QueryReader.asOf(req)
            ccy      <- currency(req, defaultCurrency)
            out      <-
              portfolio.drift(user, taxonomy, day, ccy).mapBoth(errorResponse, JsonResponse.ok(_))
          } yield out
        )
    ),
    Method.GET / "portfolio" / "targets" / string("taxonomy") / "rebalance" -> handler(
      (taxonomyText: String, req: Request) =>
        withUser(user =>
          for {
            taxonomy      <- taxonomy(taxonomyText)
            cash          <- QueryReader.withDefault(req, "cash", BigDecimal(0))(QueryReader.decimal)
            rebalanceMode <-
              QueryReader.withDefault(req, "mode", RebalanceMode.BuyOnly)(RebalanceMode.parse)
            day <- QueryReader.asOf(req)
            ccy <- currency(req, defaultCurrency)
            out <-
              portfolio
                .rebalance(user, taxonomy, cash, rebalanceMode, day, ccy)
                .mapBoth(errorResponse, JsonResponse.ok(_))
          } yield out
        )
    ),
    Method.GET / "portfolio" / "limits" -> handler((req: Request) =>
      withUser(user =>
        currency(req, defaultCurrency).flatMap(ccy =>
          portfolio.limits(user, ccy).mapBoth(errorResponse, JsonResponse.ok(_))
        )
      )
    )
  )

}
