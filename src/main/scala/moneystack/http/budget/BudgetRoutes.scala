package moneystack.http.budget

import java.time.{LocalDate, YearMonth}
import java.util.UUID

import scala.util.Try

import zio.{Tag as _, *}
import zio.http.*
import zio.json.JsonEncoder

import moneystack.http.{FeatureRoutes, JsonBody, QueryReader, RouteSupport}
import moneystack.http.ActiveBody
import moneystack.http.QueryReader.badRequest
import moneystack.http.RouteSupport.Handled
import moneystack.model.budget.*
import moneystack.model.money.{CurrencyCode, FxQuote}
import moneystack.model.Period
import moneystack.service.budget.*
import moneystack.service.portfolio.NetWorthService
import resourceserver.http.error.ApiError
import resourceserver.model.error.AuthError
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims
import resourceserver.model.Scope as TokenScope

/**
  * The caller's budget under `/budget`; accounts that others shared, and the caller accepted, are
  * readable but only their owners write.
  */
final class BudgetRoutes(
    defaultCurrency: CurrencyCode,
    money: MoneyService,
    plans: BudgetPlanService,
    insights: InsightService,
    netWorth: NetWorthService,
    merges: MergeService,
    templates: TransactionTemplateService
) {

  private val support = RouteSupport[BudgetError](BudgetRoutes.failed)
  import support.*

  // ---- query parameters ----

  private def currency(req: Request): IO[Response, CurrencyCode] =
    QueryReader.withDefault(req, "currency", defaultCurrency)(s =>
      CurrencyCode.either(s.toUpperCase)
    )

  private def budgetAccountFilter(req: Request): IO[Response, Option[List[BudgetAccountId]]] =
    QueryReader
      .repeated(req, "account")(QueryReader.uuid("account id", BudgetAccountId.assume))
      .map(budgetAccountIds => Option.when(budgetAccountIds.nonEmpty)(budgetAccountIds))

  /**
    * Period, currency and account filter, the arguments most insight routes share.
    */
  private def reportFilters(
      req: Request,
      withAccountFilter: Boolean
  ): IO[Response, (Period, CurrencyCode, Option[List[BudgetAccountId]])] =
    for {
      budgetAccountIds <- if (withAccountFilter) budgetAccountFilter(req) else ZIO.none
      (from, to)       <- QueryReader.period(req)
      _                <- ZIO.fail(badRequest("from must not be after to")).when(from.isAfter(to))
      ccy              <- currency(req)
    } yield (Period(from, to), ccy, budgetAccountIds)

  private def optionalBoolean(req: Request, name: String): IO[Response, Boolean] =
    QueryReader.withDefault(req, name, false)(QueryReader.boolean)

  private def optionalInt(req: Request, name: String, default: Int): IO[Response, Int] =
    QueryReader.withDefault(req, name, default)(QueryReader.int)

  /**
    * The payments of the user's loans when the request has `loans=true`. They are in the portfolio,
    * so the token needs the scope to read that too.
    */
  private def withLoans(req: Request)(
      work: (Subject, (LocalDate, LocalDate) => UIO[Option[List[CalendarLoanPayment]]]) => IO[
        Response,
        Response
      ]
  ): Handled =
    ZIO.serviceWithZIO[AccessTokenClaims](claims =>
      optionalBoolean(req, "loans").flatMap { loans =>
        ZIO
          .fail(ApiError.Refused(AuthError.InsufficientScope(BudgetRoutes.PortfolioScope)).response)
          .when(loans && !claims.scope.exists(_.includes(BudgetRoutes.PortfolioScope))) *>
          withUser(user =>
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

  // ---- routes ----

  private val budgetAccounts = Routes(
    Method.GET / "budget" / "accounts" -> handler((_: Request) =>
      respond(user => money.budgetAccounts(user))
    ),
    Method.POST / "budget" / "accounts" -> handler((req: Request) =>
      withBody[MoneyService.NewBudgetAccount, BudgetAccount](req, Status.Created)(
        (user, newBudgetAccount) => money.createBudgetAccount(user, newBudgetAccount)
      )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ArchiveBody](req)
            .flatMap(archiveBody =>
              money
                .setBudgetAccountArchived(user, BudgetAccountId.assume(id), archiveBody.archived)
                .map(orNotFound)
            )
        )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "shares" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ShareBody](req)
            .flatMap(shareBody =>
              money
                .shareBudgetAccount(user, BudgetAccountId.assume(id), shareBody.userId)
                .mapBoth(errorResponse, _ => Response.status(Status.NoContent))
            )
        )
    ),
    Method.DELETE / "budget" / "accounts" / uuid("id") / "shares" / string("member") ->
      handler((id: UUID, member: String, _: Request) =>
        QueryReader
          .orBadRequest(Subject.either(member))
          .flatMap(other =>
            noContent(user => money.unshareBudgetAccount(user, BudgetAccountId.assume(id), other))
          )
      ),
    Method.GET / "budget" / "invitations" -> handler((_: Request) =>
      respond(user => money.invitations(user))
    ),
    // To decline, or to leave later: DELETE /budget/accounts/{id}/shares/{own user id}
    Method.POST / "budget" / "invitations" / uuid("id") / "accept" -> handler(
      (id: UUID, _: Request) =>
        noContent(user => money.acceptInvitation(user, BudgetAccountId.assume(id)))
    )
  )

  private val catalogue = Routes(
    Method.GET / "budget" / "categories" -> handler((_: Request) =>
      respond(user => money.categories(user))
    ),
    Method.POST / "budget" / "categories" -> handler((req: Request) =>
      withBody[MoneyService.NewCategory, Category](req, Status.Created)((user, newCategory) =>
        money.createCategory(user, newCategory)
      )
    ),
    Method.POST / "budget" / "categories" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          JsonBody
            .read[ArchiveBody](req)
            .flatMap(archiveBody =>
              money
                .setCategoryArchived(user, CategoryId.assume(id), archiveBody.archived)
                .map(orNotFound)
            )
        )
    ),
    Method.PUT / "budget" / "categories" / uuid("id") / "default-tags" -> handler(
      (id: UUID, req: Request) =>
        withBody[DefaultTagsBody, MoneyService.DefaultTags](req)((user, defaultTagsBody) =>
          money.setDefaultTags(
            user,
            CategoryId.assume(id),
            defaultTagsBody.tags,
            defaultTagsBody.applyToExisting.getOrElse(false)
          )
        )
    ),
    Method.GET / "budget" / "payees" -> handler((_: Request) =>
      respond(user => money.payees(user))
    ),
    Method.POST / "budget" / "payees" -> handler((req: Request) =>
      withBody[MoneyService.NewPayee, Payee](req, Status.Created)((user, newPayee) =>
        money.createPayee(user, newPayee)
      )
    ),
    Method.GET / "budget" / "tags"  -> handler((_: Request) => respond(user => money.tags(user))),
    Method.POST / "budget" / "tags" -> handler((req: Request) =>
      withBody[TagBody, Tag](req, Status.Created)((user, tagBody) =>
        money.createTag(user, tagBody.name)
      )
    ),
    Method.PUT / "budget" / "tags" / uuid("id") / "target" -> handler((id: UUID, req: Request) =>
      withBody[TagTargetBody, Tag](req)((user, tagTargetBody) =>
        money.setTagTarget(user, TagId.assume(id), tagTargetBody.targetPct)
      )
    )
  )

  private val merging = Routes(
    Method.POST / "budget" / "categories" / uuid("id") / "merge" -> handler(
      (id: UUID, req: Request) =>
        withBody[MergeCategoryBody, MoneyApi.MergeReport](req)((user, mergeBody) =>
          merges.mergeCategories(user, CategoryId.assume(id), mergeBody.into)
        )
    ),
    Method.POST / "budget" / "payees" / uuid("id") / "merge" -> handler((id: UUID, req: Request) =>
      withBody[MergePayeeBody, MoneyApi.MergeReport](req)((user, mergeBody) =>
        merges.mergePayees(user, PayeeId.assume(id), mergeBody.into)
      )
    ),
    Method.POST / "budget" / "tags" / uuid("id") / "merge" -> handler((id: UUID, req: Request) =>
      withBody[MergeTagBody, MoneyApi.MergeReport](req)((user, mergeBody) =>
        merges.mergeTags(user, TagId.assume(id), mergeBody.into)
      )
    ),
    Method.POST / "budget" / "accounts" / uuid("id") / "merge" -> handler(
      (id: UUID, req: Request) =>
        withBody[MergeBudgetAccountBody, MoneyApi.MergeReport](req)((user, mergeBody) =>
          merges.mergeBudgetAccounts(
            user,
            BudgetAccountId.assume(id),
            mergeBody.into,
            mergeBody.deleteTransfersBetween.getOrElse(false)
          )
        )
    )
  )

  private val transactionTemplates = Routes(
    Method.GET / "budget" / "templates" -> handler((_: Request) =>
      respond(user => templates.list(user))
    ),
    Method.POST / "budget" / "templates" -> handler((req: Request) =>
      withBody[MoneyApi.NewTransactionTemplate, TransactionTemplate](req, Status.Created)(
        (user, newTransactionTemplate) => templates.create(user, newTransactionTemplate)
      )
    ),
    Method.DELETE / "budget" / "templates" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => templates.delete(user, TransactionTemplateId.assume(id)))
    ),
    Method.POST / "budget" / "templates" / uuid("id") / "use" -> handler((id: UUID, req: Request) =>
      withBody[MoneyApi.TemplateUse, Transaction](req, Status.Created)((user, templateUse) =>
        QueryReader.today.flatMap(
          templates.use(user, TransactionTemplateId.assume(id), templateUse, _)
        )
      )
    )
  )

  /**
    * The rates that the amounts of every user are converted with, so not for users.
    */
  val sharedRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.PUT / "budget" / "fx-rates" -> handler((req: Request) =>
      withBody[List[FxQuote], Map[String, Int]](req)((_, fxQuotes) =>
        money.addRates(fxQuotes).map(n => Map("saved" -> n))
      )
    )
  )

  private val transactions = Routes(
    Method.GET / "budget" / "transactions" -> handler((req: Request) =>
      withUser(user =>
        for {
          budgetAccountIds <- budgetAccountFilter(req)
          cat              <- QueryReader.optional(req, "category")(
                   QueryReader.uuid("category id", CategoryId.assume)
                 )
          text         <- QueryReader.optional(req, "q")(QueryReader.textUpTo(TransactionSearch.MaxLength))
          (from, to)   <- QueryReader.period(req)
          limit        <- QueryReader.limit(req)
          tags         <- QueryReader.repeated(req, "tag")(QueryReader.uuid("tag id", TagId.assume))
          not          <- QueryReader.repeated(req, "excludeTag")(QueryReader.uuid("tag id", TagId.assume))
          min          <- QueryReader.optional(req, "minAmountMinor")(QueryReader.long)
          max          <- QueryReader.optional(req, "maxAmountMinor")(QueryReader.long)
          ccy          <- QueryReader.optional(req, "currency")(s => CurrencyCode.either(s.toUpperCase))
          transactions <- money
                            .transactions(
                              user,
                              MoneyService
                                .Filter(
                                  budgetAccountIds.flatMap(_.headOption),
                                  cat,
                                  text,
                                  from,
                                  to,
                                  limit,
                                  tags,
                                  not,
                                  min,
                                  max,
                                  ccy
                                )
                            )
                            .mapError(errorResponse)
        } yield JsonBody.ok(transactions)
      )
    ),
    Method.POST / "budget" / "transactions" -> handler((req: Request) =>
      withBody[MoneyService.NewTransaction, Transaction](req, Status.Created)(
        (user, newTransaction) => money.addTransaction(user, newTransaction)
      )
    ),
    Method.PUT / "budget" / "transactions" / uuid("id") -> handler((id: UUID, req: Request) =>
      withBody[MoneyService.NewTransaction, Transaction](req)((user, newTransaction) =>
        money.updateTransaction(user, TransactionId.assume(id), newTransaction)
      )
    ),
    // For income the purchases it may refund, for an expense the income that may be its refund.
    Method.GET / "budget" / "transactions" / uuid("id") / "refund-suggestions" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          QueryReader
            .limit(req)
            .flatMap(limit =>
              money
                .refundSuggestions(user, TransactionId.assume(id), limit)
                .mapBoth(errorResponse, JsonBody.ok(_))
            )
        )
    ),
    // Bulk: excludes the listed transactions from reports and budgets, or brings them back.
    Method.POST / "budget" / "transactions" / "exclude-from-stats" -> handler((req: Request) =>
      withBody[ExcludeFromStatsBody, Map[String, Int]](req)((user, excludeFromStatsBody) =>
        money
          .setExcludeFromStats(user, excludeFromStatsBody.ids, excludeFromStatsBody.excluded)
          .map(n => Map("updated" -> n))
      )
    ),
    Method.DELETE / "budget" / "transactions" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => money.deleteTransaction(user, TransactionId.assume(id)))
    )
  )

  private def updatedCount(n: Int): Map[String, Int] = Map("updated" -> n)

  private val reviewAndTransfers = Routes(
    Method.GET / "budget" / "review" -> handler((req: Request) =>
      withUser(user =>
        QueryReader.limit(req).flatMap(l => money.review(user, l)).map(JsonBody.ok(_))
      )
    ),
    Method.POST / "budget" / "review" / "done" -> handler((req: Request) =>
      withBody[ReviewedBody, Map[String, Int]](req)((user, reviewedBody) =>
        money.markReviewed(user, reviewedBody.ids).map(updatedCount)
      )
    ),
    // Bulk: makes the listed expenses transfers to an account, and the listed income transfers from it.
    Method.POST / "budget" / "transactions" / "to-transfers" -> handler((req: Request) =>
      withBody[ToTransfersBody, MoneyService.BulkTransfer](req)((user, toTransfersBody) =>
        money.convertToTransfers(
          user,
          toTransfersBody.ids,
          toTransfersBody.budgetAccountId,
          toTransfersBody.dryRun.getOrElse(false)
        )
      )
    ),
    Method.POST / "budget" / "transfers" / "link" -> handler((req: Request) =>
      withBody[TransferPairsBody, MoneyService.LinkedTransfers](req)((user, transferPairsBody) =>
        money.linkTransfers(user, transferPairsBody.pairs)
      )
    ),
    Method.GET / "budget" / "transfers" / "rejected" -> handler((_: Request) =>
      respond(user => money.rejectedTransfers(user))
    ),
    Method.POST / "budget" / "transfers" / "rejected" -> handler((req: Request) =>
      withBody[TransferPairsBody, Map[String, Int]](req)((user, transferPairsBody) =>
        money.rejectTransfers(user, transferPairsBody.pairs).map(updatedCount)
      )
    ),
    Method.DELETE / "budget" / "transfers" / "rejected" / uuid("expense") / uuid("income") ->
      handler((expense: UUID, income: UUID, _: Request) =>
        noContent(user =>
          money.restoreRejected(
            user,
            MoneyService.TransferPair(TransactionId.assume(expense), TransactionId.assume(income))
          )
        )
      )
  )

  private val rules = Routes(
    Method.GET / "budget" / "rules"  -> handler((_: Request) => respond(user => money.rules(user))),
    Method.POST / "budget" / "rules" -> handler((req: Request) =>
      withBody[MoneyService.NewRule, Rule](req, Status.Created)((user, newRule) =>
        money.createRule(user, newRule)
      )
    ),
    Method.DELETE / "budget" / "rules" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => money.deleteRule(user, RuleId.assume(id)))
    )
  )

  private val importsAndTrash = Routes(
    Method.GET / "budget" / "imports" -> handler((_: Request) =>
      respond(user => money.imports(user))
    ),
    Method.DELETE / "budget" / "imports" / uuid("id") -> handler((id: UUID, _: Request) =>
      respond(user => money.undoImport(user, ImportId.assume(id)).map(n => Map("deleted" -> n)))
    ),
    Method.GET / "budget" / "trash"                           -> handler((_: Request) => respond(user => money.trash(user))),
    Method.POST / "budget" / "trash" / uuid("id") / "restore" -> handler((id: UUID, _: Request) =>
      respond(user => money.restoreTransaction(user, TransactionId.assume(id)))
    ),
    Method.DELETE / "budget" / "trash" -> handler((_: Request) =>
      respond(user => money.emptyTrash(user).map(n => Map("deleted" -> n)))
    )
  )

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
      withBody[BudgetPlanService.NewBudget, Budget](req, Status.Created)((user, newBudget) =>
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
      withBody[BudgetPlanService.NewRecurringTransaction, RecurringTransaction](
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
      withBody[BudgetPlanService.NewRejectedRecurringTransaction, RejectedRecurringTransaction](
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
    // From the first to the last day of this month, unless the caller says otherwise.
    Method.GET / "budget" / "calendar" -> handler((req: Request) =>
      withLoans(req)((user, loansDue) =>
        for {
          today <- QueryReader.today
          from  <- QueryReader.withDefault(req, "from", today.withDayOfMonth(1))(QueryReader.date)
          to    <-
            QueryReader.withDefault(req, "to", YearMonth.from(from).atEndOfMonth)(QueryReader.date)
          _            <- ZIO.fail(badRequest("from must not be after to")).when(from.isAfter(to))
          ccy          <- currency(req)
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
      withLoans(req)((user, loansDue) =>
        for {
          ccy   <- currency(req)
          today <- QueryReader.today
          // The next payment is less than two months away, also when this month's was paid early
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
      withBody[BudgetPlanService.NewObjective, Objective](req, Status.Created)(
        (user, newObjective) => plans.createObjective(user, newObjective)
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

  /**
    * An insight over the [[reportFilters]], answered as JSON.
    */
  private def insight[A: JsonEncoder](req: Request, withAccountFilter: Boolean = true)(
      report: (Subject, Period, CurrencyCode, Option[List[BudgetAccountId]]) => IO[BudgetError, A]
  ): Handled =
    withUser(user =>
      reportFilters(req, withAccountFilter).flatMap((period, ccy, budgetAccountIds) =>
        report(user, period, ccy, budgetAccountIds).mapBoth(errorResponse, JsonBody.ok(_))
      )
    )

  private val insightRoutes = Routes(
    Method.GET / "budget" / "insights" / "summary" -> handler((req: Request) =>
      insight(req)((user, period, ccy, budgetAccountIds) =>
        insights.summary(user, period, ccy, budgetAccountIds)
      )
    ),
    Method.GET / "budget" / "insights" / "categories" -> handler((req: Request) =>
      QueryReader
        .withDefault(req, "kind", CategoryKind.Expense)(CategoryKind.parse)
        .flatMap(categoryKind =>
          insight(req)((user, period, ccy, budgetAccountIds) =>
            insights.categories(user, period, categoryKind, ccy, budgetAccountIds)
          )
        )
    ),
    Method.GET / "budget" / "insights" / "trend" -> handler((req: Request) =>
      QueryReader
        .withDefault(req, "bucket", Bucket.Month)(Bucket.parse)
        .flatMap(bucket =>
          insight(req)((user, period, ccy, budgetAccountIds) =>
            insights.trend(user, period, bucket, ccy, budgetAccountIds)
          )
        )
    ),
    // These take no account filter; they ignore an `account` parameter.
    Method.GET / "budget" / "insights" / "compare" -> handler((req: Request) =>
      insight(req, withAccountFilter = false)((user, period, ccy, _) =>
        insights.compare(user, period, ccy)
      )
    ),
    Method.GET / "budget" / "insights" / "cashflow" -> handler((req: Request) =>
      insight(req, withAccountFilter = false)((user, period, ccy, _) =>
        insights.cashflow(user, period, ccy)
      )
    ),
    Method.GET / "budget" / "insights" / "balances" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.asOf(req) <*> currency(req)).flatMap((d, ccy) =>
          insights.balances(user, d, ccy).mapBoth(errorResponse, JsonBody.ok(_))
        )
      )
    ),
    Method.GET / "budget" / "insights" / "balance-history" -> handler((req: Request) =>
      insight(req, withAccountFilter = false)((user, period, ccy, _) =>
        insights.balanceHistory(user, period, ccy)
      )
    ),
    Method.GET / "budget" / "insights" / "streak" -> handler((_: Request) =>
      withUser(user => QueryReader.today.flatMap(insights.streak(user, _)).map(JsonBody.ok(_)))
    ),
    Method.GET / "budget" / "insights" / "tags" -> handler((req: Request) =>
      (QueryReader.repeated(req, "tag")(
        QueryReader.uuid("tag id", TagId.assume)
      ) <*> optionalBoolean(
        req,
        "transfers"
      )).flatMap((tags, tr) =>
        insight(req, withAccountFilter = false)((user, period, ccy, _) =>
          insights.tags(user, period, tags, ccy, tr)
        )
      )
    ),
    Method.GET / "budget" / "insights" / "unbudgeted" -> handler((req: Request) =>
      insight(req, withAccountFilter = false)((user, period, ccy, _) =>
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
          ccy   <- currency(req)
          found <- insights.recap(user, month, ccy).mapBoth(errorResponse, JsonBody.ok(_))
        } yield found
      )
    )
  )

  /**
    * What loads a large part of the user's transactions into memory or calculates for long, so the
    * server works on only a few of these at once for all users together.
    */
  val heavyRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.POST / "budget" / "accounts" / uuid("id") / "import" -> handler(
      (id: UUID, req: Request) =>
        withUser(user =>
          for {
            dry             <- optionalBoolean(req, "dryRun")
            statementFormat <-
              QueryReader.withDefault(req, "format", StatementFormat.Csv)(StatementFormat.parse)
            dateOrder <- QueryReader.optional(req, "dateOrder")(DateOrder.parse)
            body      <- bodyText(req)
            found     <-
              money
                .importStatement(
                  user,
                  BudgetAccountId.assume(id),
                  body,
                  dry,
                  statementFormat,
                  dateOrder
                )
                .mapBoth(errorResponse, JsonBody.ok(_))
          } yield found
        )
    ),
    Method.GET / "budget" / "insights" / "pivot" -> handler((req: Request) =>
      for {
        lineDimension <-
          QueryReader.withDefault(req, "lines", PivotDimension.Category)(PivotDimension.parse)
        columnDimension <-
          QueryReader.withDefault(req, "columns", PivotDimension.Month)(PivotDimension.parse)
        categoryKind <-
          QueryReader.withDefault(req, "kind", CategoryKind.Expense)(CategoryKind.parse)
        found <- insight(req)((user, period, ccy, budgetAccountIds) =>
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
    ),
    Method.GET / "budget" / "export" -> handler((req: Request) =>
      withUser(user =>
        QueryReader
          .period(req)
          .flatMap((from, to) => money.exportCsv(user, from, to).mapError(errorResponse))
          .map(csv =>
            Response(
              Status.Ok,
              Headers(Header.ContentType(MediaType.text.csv)),
              zio.http.Body.fromString(csv)
            )
          )
      )
    ),
    Method.GET / "budget" / "transfers" / "suggestions" -> handler((req: Request) =>
      withUser(user =>
        for {
          (from, to)           <- QueryReader.period(req)
          score                <- optionalInt(req, "minScore", 0)
          limit                <- QueryReader.limit(req)
          foundTransferMatches <- money.transferSuggestions(user, Period(from, to), score, limit)
        } yield JsonBody.ok(foundTransferMatches)
      )
    ),
    // Payments that keep coming back and are no recurring transaction yet.
    Method.GET / "budget" / "recurring-transactions" / "suggestions" -> handler((req: Request) =>
      withUser(user =>
        (QueryReader.today <*> QueryReader.limit(req))
          .flatMap((today, limit) => plans.recurringTransactionSuggestions(user, today, limit))
          .map(JsonBody.ok(_))
      )
    ),
    Method.POST / "budget" / "rules" / uuid("id") / "run" -> handler((id: UUID, req: Request) =>
      withUser(user =>
        optionalBoolean(req, "apply").flatMap(apply =>
          money
            .runRuleOnHistory(user, RuleId.assume(id), apply)
            .mapBoth(errorResponse, JsonBody.ok(_))
        )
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
      insight(req, withAccountFilter = false)((user, period, ccy, _) =>
        plans.unbudgetedTransactions(user, period, ccy)
      )
    )
  )

  /**
    * The others, without `heavyRoutes` and `sharedRoutes`.
    */
  val routes: Routes[AccessTokenClaims, Response] =
    budgetAccounts ++ catalogue ++ merging ++ transactionTemplates ++ transactions ++ reviewAndTransfers ++ rules ++ importsAndTrash ++ budgets ++ recurringTransactions ++ objectives ++
      insightRoutes

}

object BudgetRoutes {

  private val PortfolioScope = TokenScope(FeatureRoutes.PortfolioRead)

  /**
    * No `case _`: a new error does not compile until it has an answer. None of them hold anything
    * internal.
    */
  private def failed(budgetError: BudgetError): ApiError = {
    import BudgetError.*
    budgetError match {
      case BudgetAccountNotFound(_) | CategoryNotFound(_) | PayeeNotFound(_) | TagNotFound(_) |
          TransactionNotFound(_) | BudgetNotFound(_) | RecurringTransactionNotFound(_) |
          RejectedRecurringTransactionNotFound(_) | ObjectiveNotFound(_) | RuleNotFound(_) |
          TransactionTemplateNotFound(_) | ImportNotFound(_) =>
        ApiError.Missing(budgetError.toString)
      case ReadOnlyBudgetAccount(_) => ApiError.Forbidden(budgetError.toString)
      case RecurringTransactionFinished(_) | AlreadyRecorded(_, _) | RestoreBlocked(_) |
          TransfersBetween(_) | TooManyInvitations | TooManySharedBudgetAccounts =>
        ApiError.Conflict(budgetError.toString)
      case ImportFailed(errors)             => ApiError.Invalid(errors.mkString("; "))
      case Invalid(_) | MissingFxRate(_, _) => ApiError.Invalid(budgetError.toString)
    }
  }

}
