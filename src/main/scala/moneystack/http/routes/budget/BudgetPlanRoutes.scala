package moneystack.http.routes.budget

import java.time.{LocalDate, YearMonth}
import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{ActiveBody, QueryReader}
import moneystack.http.request.budget.{given, *}
import moneystack.http.request.QueryReader.badRequest
import moneystack.http.response.budget.given
import moneystack.http.JsonBody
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

  import budgetSupport.*

  private def periodStart(text: String): IO[Response, LocalDate] =
    ZIO.fromEither(QueryReader.date(text)).mapError(badRequest)

  private val budgets = Routes(
    Method.GET / "budget" / "budgets" -> handler((req: Request) =>
      withUser(user =>
        QueryReader
          .asOf(req)
          .flatMap(d => plans.budgets(user, d).mapBoth(errorResponse, JsonBody.ok(_)))
      )
    ),
    Method.POST / "budget" / "budgets" -> handler((req: Request) =>
      withBody[NewBudget, Budget](req, Status.Created)((user, newBudget) =>
        plans.createBudget(user, newBudget)
      )
    ),
    Method.DELETE / "budget" / "budgets" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => plans.deleteBudget(user, BudgetId.assume(id)))
    ),
    Method.PUT / "budget" / "budgets" / uuid("id") / "periods" / string("start") / "note" ->
      handler((id: UUID, start: String, req: Request) =>
        periodStart(start).flatMap(day =>
          withBody[PeriodNoteBody, BudgetPeriodMark](req)((user, periodNoteBody) =>
            plans.setPeriodNote(user, BudgetId.assume(id), day, periodNoteBody.note)
          )
        )
      ),
    Method.PUT / "budget" / "budgets" / uuid("id") / "periods" / string(
      "start"
    ) / "rollover-reset" ->
      handler((id: UUID, start: String, req: Request) =>
        periodStart(start).flatMap(day =>
          withBody[RolloverResetBody, BudgetPeriodMark](req)((user, rolloverResetBody) =>
            plans.setRolloverReset(user, BudgetId.assume(id), day, rolloverResetBody.reset)
          )
        )
      ),
    Method.GET / "budget" / "budgets" / uuid("id") / "history" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          (QueryReader.asOf(req) <*> optionalInt(req, "periods", 6)).flatMap((d, n) =>
            plans
              .budgetHistory(user, BudgetId.assume(id), d, n)
              .mapBoth(errorResponse, JsonBody.ok(_))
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
                .mapBoth(errorResponse, JsonBody.ok(_))
            )
        )
    )
  )

  private val recurringTransactions = Routes(
    Method.GET / "budget" / "recurring-transactions" -> handler((_: Request) =>
      respond(user => plans.recurringTransactions(user))
    ),
    Method.POST / "budget" / "recurring-transactions" -> handler((req: Request) =>
      withBody[NewRecurringTransaction, RecurringTransaction](
        req,
        Status.Created
      )((user, newRecurringTransaction) =>
        plans.createRecurringTransaction(user, newRecurringTransaction)
      )
    ),
    Method.GET / "budget" / "recurring-transactions" / "rejected" -> handler((_: Request) =>
      respond(user => plans.rejectedRecurringTransactions(user))
    ),
    Method.POST / "budget" / "recurring-transactions" / "rejected" -> handler((req: Request) =>
      withBody[NewRejectedRecurringTransaction, RejectedRecurringTransaction](
        req,
        Status.Created
      )((user, newRejectedRecurringTransaction) =>
        plans.rejectRecurringTransaction(user, newRejectedRecurringTransaction)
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
        } yield JsonBody.ok(Map("recorded" -> paymentCount))
      )
    ),
    Method.POST / "budget" / "recurring-transactions" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ActiveBody](req)
            .flatMap(activeBody =>
              plans
                .setRecurringTransactionActive(
                  user,
                  RecurringTransactionId.assume(id),
                  activeBody.active
                )
                .map(orNotFound)
            )
        )
    ),
    Method.POST / "budget" / "recurring-transactions" / uuid("id") / "pay" -> handler(
      (id: UUID, req: Request) =>
        withBody[PayBody, Transaction](req, Status.Created)((user, payBody) =>
          plans.pay(user, RecurringTransactionId.assume(id), payBody.date, payBody.amountMinor)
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
        withBody[NextDateBody, RecurringTransaction](req)((user, nextDateBody) =>
          plans.moveNext(user, RecurringTransactionId.assume(id), nextDateBody.date)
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
              .mapBoth(errorResponse, JsonBody.ok(_))
        } yield found
      )
    ),
    Method.GET / "budget" / "upcoming" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.today <*> optionalInt(req, "days", 30))
          .flatMap((today, days) => plans.upcoming(user, today, days.max(0).min(366)))
          .map(JsonBody.ok(_))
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
              .mapBoth(errorResponse, JsonBody.ok(_))
        } yield found
      )
    )
  )

  private val objectives = Routes(
    Method.GET / "budget" / "objectives" -> handler((_: Request) =>
      respond(user => plans.objectives(user))
    ),
    Method.POST / "budget" / "objectives" -> handler((req: Request) =>
      withBody[NewObjective, Objective](req, Status.Created)((user, newObjective) =>
        plans.createObjective(user, newObjective)
      )
    ),
    Method.POST / "budget" / "objectives" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ArchiveBody](req)
            .flatMap(archiveBody =>
              plans
                .setObjectiveArchived(user, ObjectiveId.assume(id), archiveBody.archived)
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
          .map(JsonBody.ok(_))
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
                .mapBoth(errorResponse, JsonBody.ok(_))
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
