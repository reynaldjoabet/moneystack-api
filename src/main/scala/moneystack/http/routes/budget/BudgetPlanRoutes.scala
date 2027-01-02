package moneystack.http.routes.budget

import java.time.{LocalDate, YearMonth}
import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{QueryReader, SetActiveRequest}
import moneystack.http.request.budget.{given, *}
import moneystack.http.request.JsonBodyReader
import moneystack.http.request.QueryReader.badRequest
import moneystack.http.response.budget.given
import moneystack.http.response.JsonResponse
import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Period
import moneystack.service.budget.BudgetPlanService
import moneystack.service.portfolio.NetWorthService
import resourceserver.model.token.AccessTokenClaims

/**
  * Budgets, recurring transactions, calendar, subscriptions cost, and objectives.
  */
private[budget] final class BudgetPlanRoutes(
    defaultCurrency: CurrencyCode,
    netWorth: NetWorthService,
    plans: BudgetPlanService
) {

  import budgetHandlerSupport.*

  private def periodStart(text: String): IO[Response, LocalDate] =
    ZIO.fromEither(QueryReader.date(text)).mapError(badRequest)

  private val budgets = Routes(
    Method.GET / "budget" / "budgets" -> handler((req: Request) =>
      withUser(user =>
        QueryReader
          .asOf(req)
          .flatMap(d => plans.budgets(user, d).mapBoth(errorResponse, JsonResponse.ok(_)))
      )
    ),
    Method.POST / "budget" / "budgets" -> handler((req: Request) =>
      withJsonBody[CreateBudgetRequest, Budget](req, Status.Created)((user, createBudgetRequest) =>
        plans.createBudget(user, createBudgetRequest.toNewBudget)
      )
    ),
    Method.DELETE / "budget" / "budgets" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => plans.deleteBudget(user, BudgetId.assume(id)))
    ),
    Method.PUT / "budget" / "budgets" / uuid("id") / "periods" / string("start") / "note" ->
      handler((id: UUID, start: String, req: Request) =>
        periodStart(start).flatMap(day =>
          withJsonBody[SetBudgetPeriodNoteRequest, BudgetPeriodMark](req)(
            (user, setBudgetPeriodNoteRequest) =>
              plans.setPeriodNote(user, BudgetId.assume(id), day, setBudgetPeriodNoteRequest.note)
          )
        )
      ),
    Method.PUT / "budget" / "budgets" / uuid("id") / "periods" / string(
      "start"
    ) / "rollover-reset" ->
      handler((id: UUID, start: String, req: Request) =>
        periodStart(start).flatMap(day =>
          withJsonBody[SetRolloverResetRequest, BudgetPeriodMark](req)(
            (user, setRolloverResetRequest) =>
              plans.setRolloverReset(user, BudgetId.assume(id), day, setRolloverResetRequest.reset)
          )
        )
      ),
    Method.GET / "budget" / "budgets" / uuid("id") / "history" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          (QueryReader.asOf(req) <*> optionalInt(req, "periods", 6)).flatMap((d, n) =>
            plans
              .budgetHistory(user, BudgetId.assume(id), d, n)
              .mapBoth(errorResponse, JsonResponse.ok(_))
          )
        )
    ),
    Method.GET / "budget" / "budgets" / uuid("id") / "averages" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          (QueryReader
            .asOf(req) <*> optionalInt(req, "periods", BudgetPlanService.MaxAveragePeriods))
            .flatMap((d, n) =>
              plans
                .budgetAverages(user, BudgetId.assume(id), d, n)
                .mapBoth(errorResponse, JsonResponse.ok(_))
            )
        )
    )
  )

  private val recurringTransactions = Routes(
    Method.GET / "budget" / "recurring-transactions" -> handler((_: Request) =>
      respond(user => plans.recurringTransactions(user))
    ),
    Method.POST / "budget" / "recurring-transactions" -> handler((req: Request) =>
      withJsonBody[CreateRecurringTransactionRequest, RecurringTransaction](
        req,
        Status.Created
      )((user, createRecurringTransactionRequest) =>
        plans.createRecurringTransaction(
          user,
          createRecurringTransactionRequest.toNewRecurringTransaction
        )
      )
    ),
    Method.GET / "budget" / "recurring-transactions" / "rejected" -> handler((_: Request) =>
      respond(user => plans.rejectedRecurringTransactions(user))
    ),
    Method.POST / "budget" / "recurring-transactions" / "rejected" -> handler((req: Request) =>
      withJsonBody[CreateRejectedRecurringTransactionRequest, RejectedRecurringTransaction](
        req,
        Status.Created
      )((user, createRejectedRecurringTransactionRequest) =>
        plans.rejectRecurringTransaction(
          user,
          createRejectedRecurringTransactionRequest.toNewRejectedRecurringTransaction
        )
      )
    ),
    Method.DELETE / "budget" / "recurring-transactions" / "rejected" / uuid("id") -> handler(
      (id: UUID, _: Request) =>
        noContent(user =>
          plans.restoreRejectedRecurringTransaction(user, RejectedRecurringTransactionId.assume(id))
        )
    ),
    Method.POST / "budget" / "recurring-transactions" / "process" -> handler((req: Request) =>
      withUser(user =>
        for {
          today <- QueryReader.today
          asOf  <- QueryReader.asOf(req)
          _     <-
            ZIO
              .fail(badRequest("asOf is more than a year ahead"))
              .when(asOf.isAfter(today.plusYears(1)))
          paymentCount <- plans.processDue(user, asOf)
        } yield JsonResponse.ok(Map("recorded" -> paymentCount))
      )
    ),
    Method.POST / "budget" / "recurring-transactions" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBodyReader
            .read[SetActiveRequest](req)
            .flatMap(setActiveRequest =>
              plans
                .setRecurringTransactionActive(
                  user,
                  RecurringTransactionId.assume(id),
                  setActiveRequest.active
                )
                .map(orNotFound)
            )
        )
    ),
    Method.POST / "budget" / "recurring-transactions" / uuid("id") / "pay" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[PayRecurringTransactionRequest, Transaction](req, Status.Created)(
          (user, payRecurringTransactionRequest) =>
            plans
              .pay(
                user,
                RecurringTransactionId.assume(id),
                payRecurringTransactionRequest.date,
                payRecurringTransactionRequest.amountMinor
              )
        )
    ),
    Method.POST / "budget" / "recurring-transactions" / uuid("id") / "skip" -> handler(
      (id: UUID, _: Request) =>
        respond(user =>
          plans.skip(user, RecurringTransactionId.assume(id)).map(next => Map("nextDue" -> next))
        )
    ),
    Method.PUT / "budget" / "recurring-transactions" / uuid("id") / "next-date" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[SetNextTransactionDateRequest, RecurringTransaction](req)(
          (user, setNextTransactionDateRequest) =>
            plans
              .moveNext(user, RecurringTransactionId.assume(id), setNextTransactionDateRequest.date)
        )
    ),
    Method.GET / "budget" / "calendar" -> handler((req: Request) =>
      withLoans(req, netWorth)((user, loansDue) =>
        for {
          today <- QueryReader.today
          from  <- QueryReader.withDefault(req, "from", today.withDayOfMonth(1))(QueryReader.date)
          to    <-
            QueryReader.withDefault(req, "to", YearMonth.from(from).atEndOfMonth)(QueryReader.date)
          _            <- ZIO.fail(badRequest("from must not be after to")).when(from.isAfter(to))
          ccy          <- currency(req, defaultCurrency)
          loanPayments <- loansDue(today, to)
          found        <-
            plans
              .calendar(user, Period(from, to), today, ccy, loanPayments.getOrElse(Nil))
              .mapBoth(errorResponse, JsonResponse.ok(_))
        } yield found
      )
    ),
    Method.GET / "budget" / "upcoming" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.today <*> optionalInt(req, "days", 30))
          .flatMap((today, days) => plans.upcoming(user, today, days.max(0).min(366)))
          .map(JsonResponse.ok(_))
      )
    ),
    Method.GET / "budget" / "subscriptions" / "cost" -> handler((req: Request) =>
      withLoans(req, netWorth)((user, loansDue) =>
        for {
          ccy          <- currency(req, defaultCurrency)
          today        <- QueryReader.today
          loanPayments <- loansDue(today, today.plusMonths(2))
          found        <-
            plans
              .subscriptionCost(user, ccy, today, loanPayments)
              .mapBoth(errorResponse, JsonResponse.ok(_))
        } yield found
      )
    )
  )

  private val objectives = Routes(
    Method.GET / "budget" / "objectives" -> handler((_: Request) =>
      respond(user => plans.objectives(user))
    ),
    Method.POST / "budget" / "objectives" -> handler((req: Request) =>
      withJsonBody[CreateObjectiveRequest, Objective](req, Status.Created)(
        (user, createObjectiveRequest) =>
          plans.createObjective(user, createObjectiveRequest.toNewObjective)
      )
    ),
    Method.POST / "budget" / "objectives" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBodyReader
            .read[SetArchivedRequest](req)
            .flatMap(setArchivedRequest =>
              plans
                .setObjectiveArchived(user, ObjectiveId.assume(id), setArchivedRequest.archived)
                .map(orNotFound)
            )
        )
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    budgets ++ recurringTransactions ++ objectives

  val heavyRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.GET / "budget" / "recurring-transactions" / "suggestions" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.today <*> QueryReader.limit(req))
          .flatMap((today, limit) => plans.recurringTransactionSuggestions(user, today, limit))
          .map(JsonResponse.ok(_))
      )
    ),
    Method.GET / "budget" / "budgets" / uuid("id") / "transactions" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          QueryReader
            .asOf(req)
            .flatMap(d =>
              plans
                .budgetTransactions(user, BudgetId.assume(id), d)
                .mapBoth(errorResponse, JsonResponse.ok(_))
            )
        )
    ),
    Method.GET / "budget" / "insights" / "unbudgeted" / "transactions" -> handler((req: Request) =>
      insight(req, defaultCurrency, withAccountFilter = false)((user, period, ccy, _) =>
        plans.unbudgetedTransactions(user, period, ccy)
      )
    )
  )

}
