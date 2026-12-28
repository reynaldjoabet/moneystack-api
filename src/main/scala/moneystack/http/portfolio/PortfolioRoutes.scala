package moneystack.http.portfolio

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.http.*
import zio.json.JsonEncoder

import moneystack.http.{JsonBody, QueryReader, RouteSupport}
import moneystack.http.ActiveBody
import moneystack.http.RouteSupport.Handled
import moneystack.model.money.CurrencyCode
import moneystack.model.money.FxQuote
import moneystack.model.portfolio.*
import moneystack.model.text.Title
import moneystack.service.portfolio.*
import resourceserver.http.error.ApiError
import resourceserver.model.jose.Subject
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

  private val support = RouteSupport[PortfolioError](PortfolioRoutes.failed)
  import support.*

  // ---- parameters ----

  private def currency(req: Request): IO[Response, CurrencyCode] =
    QueryReader.withDefault(req, "currency", defaultCurrency)(s =>
      CurrencyCode.either(s.toUpperCase)
    )

  /**
    * What to leave out of the net worth: `?exclude=vehicle&exclude=venture`.
    */
  private def exclusions(req: Request): IO[Response, NetWorthService.NetWorthExclusions] =
    QueryReader
      .repeated(req, "exclude")(NetWorthService.NetWorthExclusions.parse)
      .map(NetWorthService.NetWorthExclusions.all)

  /**
    * Repeated `account` parameters; none means every account.
    */
  private def accountFilter(req: Request): IO[Response, Option[List[InvestmentAccountId]]] =
    QueryReader
      .repeated(req, "account")(QueryReader.uuid("account id", InvestmentAccountId.assume))
      .map(ids => Option.when(ids.nonEmpty)(ids))

  /**
    * A taxonomy in the path. One that isn't valid can't exist, so it is a 404.
    */
  private def taxonomy(text: String): IO[Response, Taxonomy] =
    ZIO.fromEither(Taxonomy.either(text)).orElseFail(Response.status(Status.NotFound))

  /**
    * A read over the account filter, a period and a currency.
    */
  private def reportForPeriod[A: JsonEncoder](req: Request)(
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

  // ---- routes ----

  private val accounts = Routes(
    Method.GET / "portfolio" / "accounts" -> handler((_: Request) =>
      withUser(user => portfolio.accounts(user).map(JsonBody.ok(_)))
    ),
    Method.POST / "portfolio" / "accounts" -> handler((req: Request) =>
      withUser(user =>
        JsonBody
          .read[PortfolioService.NewInvestmentAccount](req)
          .flatMap(body => portfolio.createAccount(user, body))
          .map(JsonBody.created(_))
      )
    ),
    Method.POST / "portfolio" / "accounts" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ActiveBody](req)
            .flatMap(activeBody =>
              portfolio
                .setAccountActive(user, InvestmentAccountId.assume(id), activeBody.active)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "portfolio" / "accounts" / uuid("id") / "balances" -> handler(
      (id: UUID, req: Request) =>
        withBody[BalanceBody, BalanceSnapshot](req)((user, balanceBody) =>
          portfolio.recordBalance(
            user,
            BalanceSnapshot(
              InvestmentAccountId.assume(id),
              balanceBody.date,
              balanceBody.balance,
              balanceBody.invested.getOrElse(BigDecimal(0))
            )
          )
        )
    )
  )

  private val catalogue = Routes(
    Method.GET / "portfolio" / "assets" -> handler((req: Request) =>
      withUser(user =>
        for {
          after       <- QueryReader.optional(req, "after")(Symbol.either)
          limit       <- QueryReader.limit(req)
          foundAssets <- portfolio.assets(user, after, limit)
        } yield JsonBody.ok(foundAssets)
      )
    ),
    Method.POST / "portfolio" / "assets" -> handler((req: Request) =>
      withBody[PortfolioService.NewAsset, Asset](req, Status.Created)((user, newAsset) =>
        portfolio.createOwnAsset(user, newAsset)
      )
    ),
    Method.PUT / "portfolio" / "own-assets" / uuid("id") / "quotes" -> handler(
      (id: UUID, req: Request) =>
        withBody[List[PortfolioService.ClosePrice], Map[String, Int]](req)((user, closePrices) =>
          portfolio.addOwnQuotes(user, AssetId.assume(id), closePrices).map(n => Map("saved" -> n))
        )
    ),
    Method.PUT / "portfolio" / "own-assets" / uuid("id") / "classifications" / string(
      "taxonomy"
    ) -> handler((id: UUID, taxonomyText: String, req: Request) =>
      taxonomy(taxonomyText).flatMap(taxonomy =>
        withBody[List[CategoryWeight], List[Classification]](req)((user, categoryWeights) =>
          portfolio.classifyOwn(
            user,
            AssetId.assume(id),
            taxonomy,
            categoryWeights.map(c => c.category -> c.weightBps)
          )
        )
      )
    ),
    Method.GET / "portfolio" / "assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, _: Request) =>
        withUser(user => portfolio.priceSource(user, AssetId.assume(id)).map(orNotFound))
    ),
    Method.PUT / "portfolio" / "own-assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, req: Request) =>
        withBody[PortfolioService.NewPriceSource, PriceSource](req)((user, newPriceSource) =>
          portfolio.setOwnPriceSource(user, AssetId.assume(id), newPriceSource)
        )
    ),
    Method.DELETE / "portfolio" / "own-assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, _: Request) =>
        noContent(user => portfolio.deleteOwnPriceSource(user, AssetId.assume(id)))
    ),
    Method.GET / "portfolio" / "price-alerts" -> handler((_: Request) =>
      withUser(user => priceAlerts.list(user).map(JsonBody.ok(_)))
    ),
    Method.POST / "portfolio" / "price-alerts" -> handler((req: Request) =>
      withBody[PortfolioApi.NewPriceAlert, PriceAlert](req, Status.Created)(priceAlerts.create)
    ),
    Method.DELETE / "portfolio" / "price-alerts" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => priceAlerts.delete(user, PriceAlertId.assume(id)))
    ),
    Method.GET / "portfolio" / "watchlist" ->
      handler((_: Request) =>
        withUser(user =>
          QueryReader.today.flatMap(portfolio.watchlist(user, _)).map(JsonBody.ok(_))
        )
      ),
    Method.PUT / "portfolio" / "watchlist" / uuid("asset") -> handler((id: UUID, _: Request) =>
      noContent(user => portfolio.watch(user, AssetId.assume(id)))
    ),
    Method.DELETE / "portfolio" / "watchlist" / uuid("asset") -> handler((id: UUID, _: Request) =>
      noContent(user => portfolio.unwatch(user, AssetId.assume(id)))
    )
  )

  /**
    * What the portfolios of every user are valued and sorted with, so not for users.
    */
  val sharedRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.POST / "portfolio" / "shared-assets" -> handler((req: Request) =>
      withBody[PortfolioService.NewAsset, Asset](req, Status.Created)((_, newAsset) =>
        portfolio.createSharedAsset(newAsset)
      )
    ),
    Method.PUT / "portfolio" / "assets" / uuid("id") / "classifications" / string("taxonomy") ->
      handler((id: UUID, taxonomyText: String, req: Request) =>
        taxonomy(taxonomyText).flatMap(taxonomy =>
          withBody[List[CategoryWeight], List[Classification]](req)((_, categoryWeights) =>
            portfolio
              .classifyShared(
                AssetId.assume(id),
                taxonomy,
                categoryWeights.map(c => c.category -> c.weightBps)
              )
          )
        )
      ),
    Method.PUT / "portfolio" / "assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, req: Request) =>
        withBody[PortfolioService.NewPriceSource, PriceSource](req)((_, newPriceSource) =>
          portfolio.setSharedPriceSource(AssetId.assume(id), newPriceSource)
        )
    ),
    Method.DELETE / "portfolio" / "assets" / uuid("id") / "price-source" -> handler(
      (id: UUID, _: Request) =>
        noContent(_ => portfolio.deleteSharedPriceSource(AssetId.assume(id)))
    ),
    Method.PUT / "portfolio" / "quotes" -> handler((req: Request) =>
      withBody[List[Quote], Map[String, Int]](req)((_, quotes) =>
        portfolio.addSharedQuotes(quotes).map(n => Map("saved" -> n))
      )
    ),
    Method.PUT / "portfolio" / "fx-rates" -> handler((req: Request) =>
      withBody[List[FxQuote], Map[String, Int]](req)((_, fxQuotes) =>
        portfolio.addFxRates(fxQuotes).map(n => Map("saved" -> n))
      )
    )
  )

  private val activityList = Routes(
    Method.GET / "portfolio" / "activities" -> handler((req: Request) =>
      withUser(user =>
        for {
          ids        <- accountFilter(req)
          (from, to) <- QueryReader.period(req)
          limit      <- QueryReader.limit(req)
          activities <-
            portfolio.activities(user, ids.flatMap(_.headOption), from, to, limit)
        } yield JsonBody.ok(activities)
      )
    )
  )

  private val activityChanges = Routes(
    Method.POST / "portfolio" / "activities" -> handler((req: Request) =>
      withBody[PortfolioService.NewActivity, Activity](req, Status.Created)((user, newActivity) =>
        portfolio.addActivity(user, newActivity)
      )
    ),
    Method.PUT / "portfolio" / "activities" / uuid("id") -> handler((id: UUID, req: Request) =>
      withBody[PortfolioService.NewActivity, Activity](req)((user, newActivity) =>
        portfolio.updateActivity(user, ActivityId.assume(id), newActivity)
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
          ccy <- currency(req)
          out <- portfolio.holdings(user, ids, day, ccy).mapBoth(errorResponse, JsonBody.ok(_))
        } yield out
      )
    ),
    Method.GET / "portfolio" / "history" -> handler((req: Request) =>
      reportForPeriod(req)(portfolio.history)
    ),
    Method.GET / "portfolio" / "performance" -> handler((req: Request) =>
      reportForPeriod(req)(portfolio.performance)
    ),
    Method.GET / "portfolio" / "income" -> handler((req: Request) =>
      reportForPeriod(req)(portfolio.income)
    ),
    Method.GET / "portfolio" / "realized" -> handler((req: Request) =>
      reportForPeriod(req)(portfolio.realized)
    ),
    Method.GET / "portfolio" / "allocation" -> handler((req: Request) =>
      withUser(user =>
        for {
          taxonomyText <-
            QueryReader.withDefault(req, "taxonomy", Analytics.AssetKindTaxonomy)(QueryReader.text)
          day <- QueryReader.asOf(req)
          ccy <- currency(req)
          out <- portfolio
                   .allocation(user, taxonomyText, day, ccy)
                   .mapBoth(errorResponse, JsonBody.ok(_))
        } yield out
      )
    )
  )

  private val targets = Routes(
    Method.PUT / "portfolio" / "targets" / string("taxonomy") -> handler(
      (taxonomyText: String, req: Request) =>
        taxonomy(taxonomyText).flatMap(taxonomy =>
          withBody[List[CategoryWeight], List[AllocationTarget]](req)((user, categoryWeights) =>
            portfolio.setTargets(
              user,
              taxonomy,
              categoryWeights.map(c => c.category -> c.weightBps)
            )
          )
        )
    )
  )

  private val limits = Routes(
    Method.POST / "portfolio" / "limits" -> handler((req: Request) =>
      withBody[PortfolioService.NewLimit, ContributionLimit](req, Status.Created)(
        (user, newLimit) => portfolio.createLimit(user, newLimit)
      )
    ),
    Method.DELETE / "portfolio" / "limits" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => portfolio.deleteLimit(user, LimitId.assume(id)))
    )
  )

  private val planningRoutes = Routes(
    Method.POST / "portfolio" / "goals" -> handler((req: Request) =>
      withBody[GoalService.NewGoal, Goal](req, Status.Created)((user, newGoal) =>
        planning.createGoal(user, newGoal)
      )
    ),
    Method.DELETE / "portfolio" / "goals" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => planning.deleteGoal(user, GoalId.assume(id)))
    ),
    Method.POST / "portfolio" / "planning" / "save-up" -> handler((req: Request) =>
      withUser(_ =>
        (JsonBody.read[SaveUpInput](req) <*> QueryReader.asOf(req)).map((saveUpInput, day) =>
          eitherResponse(planning.saveUp(saveUpInput, day))
        )
      )
    ),
    Method.POST / "portfolio" / "planning" / "fire" -> handler((req: Request) =>
      withUser(_ =>
        JsonBody
          .read[FireBody](req)
          .map(body => eitherResponse(planning.fire(body.input)))
      )
    )
  )

  private val netWorthRoutes = Routes(
    Method.GET / "portfolio" / "alt-assets" ->
      handler((_: Request) => withUser(user => netWorth.altAssets(user).map(JsonBody.ok(_)))),
    Method.POST / "portfolio" / "alt-assets" -> handler((req: Request) =>
      withBody[NetWorthService.NewAltAsset, AltAsset](req, Status.Created)((user, newAltAsset) =>
        netWorth.createAltAsset(user, newAltAsset)
      )
    ),
    Method.POST / "portfolio" / "alt-assets" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ActiveBody](req)
            .flatMap(activeBody =>
              netWorth
                .setAltAssetActive(user, AltAssetId.assume(id), activeBody.active)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "portfolio" / "alt-assets" / uuid("id") / "valuations" -> handler(
      (id: UUID, req: Request) =>
        withBody[ValuationBody, AltValuation](req)((user, valuationBody) =>
          netWorth.addValuation(
            user,
            AltValuation(
              AltAssetId.assume(id),
              valuationBody.date,
              valuationBody.value,
              valuationBody.source.getOrElse(Title("manual"))
            )
          )
        )
    ),
    Method.GET / "portfolio" / "liabilities" ->
      handler((_: Request) => withUser(user => netWorth.liabilities(user).map(JsonBody.ok(_)))),
    // The payments of all loans in the next `days` days, today included.
    Method.GET / "portfolio" / "liabilities" / "upcoming" -> handler((req: Request) =>
      withUser(user =>
        for {
          today    <- QueryReader.today
          days     <- QueryReader.withDefault(req, "days", 30)(QueryReader.int)
          upcoming <-
            netWorth.upcomingPayments(user, today, today.plusDays(days.max(0).min(366).toLong))
        } yield JsonBody.ok(upcoming)
      )
    ),
    Method.POST / "portfolio" / "liabilities" -> handler((req: Request) =>
      withBody[NetWorthService.NewLiability, Liability](req, Status.Created)((user, newLiability) =>
        netWorth.createLiability(user, newLiability)
      )
    ),
    Method.POST / "portfolio" / "liabilities" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ActiveBody](req)
            .flatMap(activeBody =>
              netWorth
                .setLiabilityActive(user, LiabilityId.assume(id), activeBody.active)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "portfolio" / "liabilities" / uuid("id") / "statements" -> handler(
      (id: UUID, req: Request) =>
        withBody[StatementBody, LiabilityStatement](req)((user, statementBody) =>
          netWorth
            .addStatement(
              user,
              LiabilityStatement(LiabilityId.assume(id), statementBody.date, statementBody.balance)
            )
        )
    ),
    Method.GET / "portfolio" / "liabilities" / uuid("id") / "payments" -> handler(
      (id: UUID, _: Request) => respond(user => netWorth.payments(user, LiabilityId.assume(id)))
    ),
    Method.POST / "portfolio" / "liabilities" / uuid("id") / "payments" -> handler(
      (id: UUID, req: Request) =>
        withBody[NetWorthService.NewLoanPayment, LoanPayment](req, Status.Created)(
          (user, newLoanPayment) =>
            netWorth.addPayment(user, LiabilityId.assume(id), newLoanPayment)
        )
    ),
    Method.DELETE / "portfolio" / "liabilities" / uuid("id") / "payments" / uuid("payment") ->
      handler((id: UUID, payment: UUID, _: Request) =>
        noContent(user =>
          netWorth.deletePayment(user, LiabilityId.assume(id), LoanPaymentId.assume(payment))
        )
      ),
    Method.GET / "portfolio" / "liabilities" / uuid("id") / "schedule" -> handler(
      (id: UUID, _: Request) => respond(user => netWorth.schedule(user, LiabilityId.assume(id)))
    )
  )

  private val ventureRoutes = Routes(
    Method.GET / "portfolio" / "venture-platforms" ->
      handler((_: Request) => withUser(user => ventures.platforms(user).map(JsonBody.ok(_)))),
    Method.POST / "portfolio" / "venture-platforms" -> handler((req: Request) =>
      withBody[VentureService.NewVenturePlatform, VenturePlatform](req, Status.Created)(
        (user, newVenturePlatform) => ventures.createPlatform(user, newVenturePlatform)
      )
    ),
    Method.DELETE / "portfolio" / "venture-platforms" / uuid("id") -> handler(
      (id: UUID, _: Request) =>
        noContent(user => ventures.deletePlatform(user, VenturePlatformId.assume(id)))
    ),
    Method.GET / "portfolio" / "ventures" -> handler((req: Request) =>
      withUser(user =>
        QueryReader.asOf(req).flatMap(day => ventures.deals(user, day).map(JsonBody.ok(_)))
      )
    ),
    Method.POST / "portfolio" / "ventures" -> handler((req: Request) =>
      withBody[VentureService.NewVentureDeal, VentureDeal](req, Status.Created)(
        (user, newVentureDeal) => ventures.createDeal(user, newVentureDeal)
      )
    ),
    Method.GET / "portfolio" / "ventures" / uuid("id") -> handler((id: UUID, req: Request) =>
      withUser(user =>
        QueryReader
          .asOf(req)
          .flatMap(day => responseOf(ventures.deal(user, VentureDealId.assume(id), day)))
      )
    ),
    Method.DELETE / "portfolio" / "ventures" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => ventures.deleteDeal(user, VentureDealId.assume(id)))
    ),
    Method.POST / "portfolio" / "ventures" / uuid("id") / "events" -> handler(
      (id: UUID, req: Request) =>
        withBody[VentureService.NewVentureEvent, VentureEvent](req, Status.Created)(
          (user, newVentureEvent) =>
            ventures.addEvent(user, VentureDealId.assume(id), newVentureEvent)
        )
    ),
    Method.DELETE / "portfolio" / "ventures" / uuid("id") / "events" / uuid("event") -> handler(
      (id: UUID, event: UUID, _: Request) =>
        noContent(user =>
          ventures.deleteEvent(user, VentureDealId.assume(id), VentureEventId.assume(event))
        )
    )
  )

  /**
    * What loads all activities of an account or of the user into memory, also to check a change, so
    * the server works on only a few of these at once for all users together.
    */
  val heavyRoutes: Routes[AccessTokenClaims, Response] = activityChanges ++ readModels ++ Routes(
    Method.POST / "portfolio" / "accounts" / uuid("id") / "import" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          for {
            dry <- QueryReader.withDefault(req, "dryRun", false)(QueryReader.boolean)
            csv <- bodyText(req)
            out <- portfolio
                     .importCsv(user, InvestmentAccountId.assume(id), csv, dry)
                     .mapBoth(errorResponse, JsonBody.ok(_))
          } yield out
        )
    ),
    Method.GET / "portfolio" / "targets" / string("taxonomy") / "drift" -> handler(
      (taxonomyText: String, req: Request) =>
        withUser(user =>
          for {
            taxonomy <- taxonomy(taxonomyText)
            day      <- QueryReader.asOf(req)
            ccy      <- currency(req)
            out      <- portfolio.drift(user, taxonomy, day, ccy).mapBoth(errorResponse, JsonBody.ok(_))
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
            ccy <- currency(req)
            out <-
              portfolio
                .rebalance(user, taxonomy, cash, rebalanceMode, day, ccy)
                .mapBoth(errorResponse, JsonBody.ok(_))
          } yield out
        )
    ),
    Method.GET / "portfolio" / "limits" -> handler((req: Request) =>
      withUser(user =>
        currency(req).flatMap(ccy =>
          portfolio.limits(user, ccy).mapBoth(errorResponse, JsonBody.ok(_))
        )
      )
    ),
    Method.GET / "portfolio" / "goals" -> handler((req: Request) =>
      withUser(user =>
        QueryReader
          .asOf(req)
          .flatMap(day => planning.goals(user, day).mapBoth(errorResponse, JsonBody.ok(_)))
      )
    ),
    Method.GET / "portfolio" / "net-worth" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.asOf(req) <*> currency(req) <*> exclusions(req)).flatMap((day, ccy, without) =>
          netWorth.netWorthOn(user, day, ccy, without).mapBoth(errorResponse, JsonBody.ok(_))
        )
      )
    ),
    Method.GET / "portfolio" / "net-worth" / "history" -> handler((req: Request) =>
      withUser(user =>
        for {
          (from, to) <- QueryReader.period(req)
          ccy        <- currency(req)
          without    <- exclusions(req)
          out        <-
            netWorth.history(user, from, to, ccy, without).mapBoth(errorResponse, JsonBody.ok(_))
        } yield out
      )
    )
  )

  /**
    * The others, without `heavyRoutes` and `sharedRoutes`.
    */
  val routes: Routes[AccessTokenClaims, Response] =
    accounts ++ catalogue ++ activityList ++ targets ++ limits ++ planningRoutes ++ netWorthRoutes ++ ventureRoutes

}

object PortfolioRoutes {

  /**
    * No `case _`: a new error does not compile until it has an answer. None of them hold anything
    * internal.
    */
  private def failed(portfolioError: PortfolioError): ApiError = {
    import PortfolioError.*
    portfolioError match {
      case AccountNotFound(_) | AssetNotFound(_) | ActivityNotFound(_) | GoalNotFound(_) |
          LimitNotFound(_) | AltAssetNotFound(_) | LiabilityNotFound(_) | LoanPaymentNotFound(_) |
          VenturePlatformNotFound(_) | VentureDealNotFound(_) | VentureEventNotFound(_) |
          PriceAlertNotFound(_) =>
        ApiError.Missing(portfolioError.toString)
      case DuplicateSymbol(_) | InsufficientQuantity(_, _, _, _) | TooManyAssets |
          TooManyPriceSources | TooManyPriceAlerts | ImpossibleVentureEvents(_) =>
        ApiError.Conflict(portfolioError.toString)
      case ImportFailed(errors) => ApiError.Invalid(errors.mkString("; "))
      case InvalidActivity(_) | CurrencyMismatch(_, _) | MissingFxRate(_, _) | WrongTracking(_, _) |
          InvalidPeriod(_, _) | InvalidTargets(_) | InvalidInput(_) =>
        ApiError.Invalid(portfolioError.toString)
    }
  }

}
