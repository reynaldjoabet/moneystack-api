package moneystack.http.routes.budget

import java.time.YearMonth

import scala.util.Try

import zio.*
import zio.http.*

import moneystack.http.request.QueryReader
import moneystack.http.response.budget.given
import moneystack.http.response.JsonResponse
import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.service.budget.{BudgetPlanService, InsightService}
import resourceserver.model.token.AccessTokenClaims

/**
  * Budget analytics and insight endpoints, including pivot tables.
  */
private[budget] final class BudgetInsightRoutes(
    defaultCurrency: CurrencyCode,
    plans: BudgetPlanService,
    insights: InsightService
) {

  import budgetUserRequestHandler.*

  val routes: Routes[AccessTokenClaims, Response] = Routes(
    Method.GET / "budget" / "insights" / "summary" -> handler((req: Request) =>
      insight(req, defaultCurrency)((user, period, ccy, budgetAccountIds) =>
        insights.summary(user, period, ccy, budgetAccountIds)
      )
    ),
    Method.GET / "budget" / "insights" / "categories" -> handler((req: Request) =>
      QueryReader
        .withDefault(req, "kind", CategoryKind.Expense)(CategoryKind.parse)
        .flatMap(categoryKind =>
          insight(req, defaultCurrency)((user, period, ccy, budgetAccountIds) =>
            insights.categories(user, period, categoryKind, ccy, budgetAccountIds)
          )
        )
    ),
    Method.GET / "budget" / "insights" / "trend" -> handler((req: Request) =>
      QueryReader
        .withDefault(req, "bucket", Bucket.Month)(Bucket.parse)
        .flatMap(bucket =>
          insight(req, defaultCurrency)((user, period, ccy, budgetAccountIds) =>
            insights.trend(user, period, bucket, ccy, budgetAccountIds)
          )
        )
    ),
    Method.GET / "budget" / "insights" / "compare" -> handler((req: Request) =>
      insight(req, defaultCurrency, withAccountFilter = false)((user, period, ccy, _) =>
        insights.compare(user, period, ccy)
      )
    ),
    Method.GET / "budget" / "insights" / "cashflow" -> handler((req: Request) =>
      insight(req, defaultCurrency, withAccountFilter = false)((user, period, ccy, _) =>
        insights.cashflow(user, period, ccy)
      )
    ),
    Method.GET / "budget" / "insights" / "balances" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.asOf(req) <*> currency(req, defaultCurrency)).flatMap((d, ccy) =>
          insights.balances(user, d, ccy).mapBoth(errorResponse, JsonResponse.ok(_))
        )
      )
    ),
    Method.GET / "budget" / "insights" / "balance-history" -> handler((req: Request) =>
      insight(req, defaultCurrency, withAccountFilter = false)((user, period, ccy, _) =>
        insights.balanceHistory(user, period, ccy)
      )
    ),
    Method.GET / "budget" / "insights" / "streak" -> handler((_: Request) =>
      withUser(user => QueryReader.today.flatMap(insights.streak(user, _)).map(JsonResponse.ok(_)))
    ),
    Method.GET / "budget" / "insights" / "tags" -> handler((req: Request) =>
      (QueryReader.repeated(req, "tag")(
        QueryReader.uuid("tag id", TagId.assume)
      ) <*> optionalBoolean(
        req,
        "transfers"
      )).flatMap((tags, tr) =>
        insight(req, defaultCurrency, withAccountFilter = false)((user, period, ccy, _) =>
          insights.tags(user, period, tags, ccy, tr)
        )
      )
    ),
    Method.GET / "budget" / "insights" / "unbudgeted" -> handler((req: Request) =>
      insight(req, defaultCurrency, withAccountFilter = false)((user, period, ccy, _) =>
        plans.unbudgeted(user, period, ccy)
      )
    ),
    Method.GET / "budget" / "insights" / "recap" -> handler((req: Request) =>
      withUser(user =>
        for {
          today <- QueryReader.today
          month <-
            QueryReader.withDefault(req, "month", YearMonth.from(today))(s =>
              Try(YearMonth.parse(s)).toOption.toRight(s"invalid month: $s (expected YYYY-MM)")
            )
          ccy   <- currency(req, defaultCurrency)
          found <- insights.recap(user, month, ccy).mapBoth(errorResponse, JsonResponse.ok(_))
        } yield found
      )
    )
  )

  val heavyRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.GET / "budget" / "insights" / "pivot" -> handler((req: Request) =>
      for {
        lineDimension <-
          QueryReader.withDefault(req, "lines", PivotDimension.Category)(PivotDimension.parse)
        columnDimension <-
          QueryReader.withDefault(req, "columns", PivotDimension.Month)(PivotDimension.parse)
        categoryKind <-
          QueryReader.withDefault(req, "kind", CategoryKind.Expense)(CategoryKind.parse)
        found <- insight(req, defaultCurrency)((user, period, ccy, budgetAccountIds) =>
                   insights
                     .pivot(
                       user,
                       lineDimension,
                       columnDimension,
                       period,
                       categoryKind,
                       ccy,
                       budgetAccountIds
                     )
                 )
      } yield found
    )
  )

}
