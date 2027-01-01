package moneystack.http.routes.portfolio

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{ActiveBody, QueryReader}
import moneystack.http.request.portfolio.{given, *}
import moneystack.http.response.portfolio.given
import moneystack.http.JsonBody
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

  import portfolioSupport.*

  private val planningRoutes = Routes(
    Method.POST / "portfolio" / "goals" -> handler((req: Request) =>
      withBody[NewGoal, Goal](req, Status.Created)((user, newGoal) =>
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
      withBody[NewAltAsset, AltAsset](req, Status.Created)((user, newAltAsset) =>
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
      withBody[NewLiability, Liability](req, Status.Created)((user, newLiability) =>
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
        withBody[NewLoanPayment, LoanPayment](req, Status.Created)((user, newLoanPayment) =>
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
      withBody[NewVenturePlatform, VenturePlatform](req, Status.Created)(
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
      withBody[NewVentureDeal, VentureDeal](req, Status.Created)((user, newVentureDeal) =>
        ventures.createDeal(user, newVentureDeal)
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
        withBody[NewVentureEvent, VentureEvent](req, Status.Created)((user, newVentureEvent) =>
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

  val routes: Routes[AccessTokenClaims, Response] =
    planningRoutes ++ netWorthRoutes ++ ventureRoutes

  val heavyRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.GET / "portfolio" / "goals" -> handler((req: Request) =>
      withUser(user =>
        QueryReader
          .asOf(req)
          .flatMap(day => planning.goals(user, day).mapBoth(errorResponse, JsonBody.ok(_)))
      )
    ),
    Method.GET / "portfolio" / "net-worth" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.asOf(req) <*> currency(req, defaultCurrency) <*> exclusions(req)).flatMap(
          (day, ccy, without) =>
            netWorth.netWorthOn(user, day, ccy, without).mapBoth(errorResponse, JsonBody.ok(_))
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
            netWorth.history(user, from, to, ccy, without).mapBoth(errorResponse, JsonBody.ok(_))
        } yield out
      )
    )
  )

}
