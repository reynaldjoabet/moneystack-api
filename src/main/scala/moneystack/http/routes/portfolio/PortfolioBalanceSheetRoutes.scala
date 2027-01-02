package moneystack.http.routes.portfolio

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{QueryReader, SetActiveRequest}
import moneystack.http.request.portfolio.{given, *}
import moneystack.http.request.JsonBodyReader
import moneystack.http.response.portfolio.given
import moneystack.http.response.JsonResponse
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.Title
import moneystack.service.portfolio.{GoalService, NetWorthService, VentureService}
import resourceserver.model.token.AccessTokenClaims

/**
  * Goals, planning calculators, alternative assets, liabilities, net worth, and venture deals.
  */
private[portfolio] final class PortfolioBalanceSheetRoutes(
    defaultCurrency: CurrencyCode,
    planning: GoalService,
    netWorth: NetWorthService,
    ventures: VentureService
) {

  import portfolioHandlerSupport.*

  private val planningRoutes = Routes(
    Method.POST / "portfolio" / "goals" -> handler((req: Request) =>
      withJsonBody[CreateGoalRequest, Goal](req, Status.Created)((user, createGoalRequest) =>
        planning.createGoal(user, createGoalRequest.toNewGoal)
      )
    ),
    Method.DELETE / "portfolio" / "goals" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => planning.deleteGoal(user, GoalId.assume(id)))
    ),
    Method.POST / "portfolio" / "planning" / "save-up" -> handler((req: Request) =>
      withUser(_ =>
        (JsonBodyReader.read[CalculateSaveUpRequest](req) <*> QueryReader.asOf(req)).map(
          (calculateSaveUpRequest, day) =>
            fromEither(planning.saveUp(calculateSaveUpRequest.toSaveUpInput, day))
        )
      )
    ),
    Method.POST / "portfolio" / "planning" / "fire" -> handler((req: Request) =>
      withUser(_ =>
        JsonBodyReader
          .read[SimulateFireRequest](req)
          .map(simulateFireRequest => fromEither(planning.fire(simulateFireRequest.toFireInput)))
      )
    )
  )

  private val netWorthRoutes = Routes(
    Method.GET / "portfolio" / "alt-assets" ->
      handler((_: Request) => withUser(user => netWorth.altAssets(user).map(JsonResponse.ok(_)))),
    Method.POST / "portfolio" / "alt-assets" -> handler((req: Request) =>
      withJsonBody[CreateAltAssetRequest, AltAsset](req, Status.Created)(
        (user, createAltAssetRequest) =>
          netWorth.createAltAsset(user, createAltAssetRequest.toNewAltAsset)
      )
    ),
    Method.POST / "portfolio" / "alt-assets" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBodyReader
            .read[SetActiveRequest](req)
            .flatMap(setActiveRequest =>
              netWorth
                .setAltAssetActive(user, AltAssetId.assume(id), setActiveRequest.active)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "portfolio" / "alt-assets" / uuid("id") / "valuations" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[AddAssetValuationRequest, AltValuation](req)(
          (user, addAssetValuationRequest) =>
            netWorth.addValuation(
              user,
              AltValuation(
                AltAssetId.assume(id),
                addAssetValuationRequest.date,
                addAssetValuationRequest.value,
                addAssetValuationRequest.source.getOrElse(Title("manual"))
              )
            )
        )
    ),
    Method.GET / "portfolio" / "liabilities" ->
      handler((_: Request) => withUser(user => netWorth.liabilities(user).map(JsonResponse.ok(_)))),
    Method.GET / "portfolio" / "liabilities" / "upcoming" -> handler((req: Request) =>
      withUser(user =>
        for {
          today    <- QueryReader.today
          days     <- QueryReader.withDefault(req, "days", 30)(QueryReader.int)
          upcoming <-
            netWorth.upcomingPayments(user, today, today.plusDays(days.max(0).min(366).toLong))
        } yield JsonResponse.ok(upcoming)
      )
    ),
    Method.POST / "portfolio" / "liabilities" -> handler((req: Request) =>
      withJsonBody[CreateLiabilityRequest, Liability](req, Status.Created)(
        (user, createLiabilityRequest) =>
          netWorth.createLiability(user, createLiabilityRequest.toNewLiability)
      )
    ),
    Method.POST / "portfolio" / "liabilities" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBodyReader
            .read[SetActiveRequest](req)
            .flatMap(setActiveRequest =>
              netWorth
                .setLiabilityActive(user, LiabilityId.assume(id), setActiveRequest.active)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "portfolio" / "liabilities" / uuid("id") / "statements" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[AddLiabilityStatementRequest, LiabilityStatement](req)(
          (user, addLiabilityStatementRequest) =>
            netWorth
              .addStatement(
                user,
                LiabilityStatement(
                  LiabilityId.assume(id),
                  addLiabilityStatementRequest.date,
                  addLiabilityStatementRequest.balance
                )
              )
        )
    ),
    Method.GET / "portfolio" / "liabilities" / uuid("id") / "payments" -> handler(
      (id: UUID, _: Request) => respond(user => netWorth.payments(user, LiabilityId.assume(id)))
    ),
    Method.POST / "portfolio" / "liabilities" / uuid("id") / "payments" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[CreateLoanPaymentRequest, LoanPayment](req, Status.Created)(
          (user, createLoanPaymentRequest) =>
            netWorth
              .addPayment(user, LiabilityId.assume(id), createLoanPaymentRequest.toNewLoanPayment)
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
      handler((_: Request) => withUser(user => ventures.platforms(user).map(JsonResponse.ok(_)))),
    Method.POST / "portfolio" / "venture-platforms" -> handler((req: Request) =>
      withJsonBody[CreateVenturePlatformRequest, VenturePlatform](req, Status.Created)(
        (user, createVenturePlatformRequest) =>
          ventures.createPlatform(user, createVenturePlatformRequest.toNewVenturePlatform)
      )
    ),
    Method.DELETE / "portfolio" / "venture-platforms" / uuid("id") -> handler(
      (id: UUID, _: Request) =>
        noContent(user => ventures.deletePlatform(user, VenturePlatformId.assume(id)))
    ),
    Method.GET / "portfolio" / "ventures" -> handler((req: Request) =>
      withUser(user =>
        QueryReader.asOf(req).flatMap(day => ventures.deals(user, day).map(JsonResponse.ok(_)))
      )
    ),
    Method.POST / "portfolio" / "ventures" -> handler((req: Request) =>
      withJsonBody[CreateVentureDealRequest, VentureDeal](req, Status.Created)(
        (user, createVentureDealRequest) =>
          ventures.createDeal(user, createVentureDealRequest.toNewVentureDeal)
      )
    ),
    Method.GET / "portfolio" / "ventures" / uuid("id") -> handler((id: UUID, req: Request) =>
      withUser(user =>
        QueryReader
          .asOf(req)
          .flatMap(day => toResponse(ventures.deal(user, VentureDealId.assume(id), day)))
      )
    ),
    Method.DELETE / "portfolio" / "ventures" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => ventures.deleteDeal(user, VentureDealId.assume(id)))
    ),
    Method.POST / "portfolio" / "ventures" / uuid("id") / "events" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[CreateVentureEventRequest, VentureEvent](req, Status.Created)(
          (user, createVentureEventRequest) =>
            ventures
              .addEvent(user, VentureDealId.assume(id), createVentureEventRequest.toNewVentureEvent)
        )
    ),
    Method.DELETE / "portfolio" / "ventures" / uuid("id") / "events" / uuid("event") -> handler(
      (id: UUID, event: UUID, _: Request) =>
        noContent(user =>
          ventures.deleteEvent(user, VentureDealId.assume(id), VentureEventId.assume(event))
        )
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    planningRoutes ++ netWorthRoutes ++ ventureRoutes

  val heavyRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.GET / "portfolio" / "goals" -> handler((req: Request) =>
      withUser(user =>
        QueryReader
          .asOf(req)
          .flatMap(day => planning.goals(user, day).mapBoth(errorResponse, JsonResponse.ok(_)))
      )
    ),
    Method.GET / "portfolio" / "net-worth" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.asOf(req) <*> currency(req, defaultCurrency) <*> exclusions(req)).flatMap(
          (day, ccy, without) =>
            netWorth.netWorthOn(user, day, ccy, without).mapBoth(errorResponse, JsonResponse.ok(_))
        )
      )
    ),
    Method.GET / "portfolio" / "net-worth" / "history" -> handler((req: Request) =>
      withUser(user =>
        for {
          (from, to) <- QueryReader.period(req)
          ccy        <- currency(req, defaultCurrency)
          without    <- exclusions(req)
          out        <-
            netWorth
              .history(user, from, to, ccy, without)
              .mapBoth(errorResponse, JsonResponse.ok(_))
        } yield out
      )
    )
  )

}
