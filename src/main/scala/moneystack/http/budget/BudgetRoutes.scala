package moneystack.http.budget

import java.time.{LocalDate, YearMonth}
import java.util.UUID

import scala.util.Try

import zio.{Schedule as _, Tag as _, *}
import zio.http.*
import zio.json.JsonEncoder

import moneystack.http.{JsonBody, QueryReader, RouteSupport}
import moneystack.http.QueryReader.bad
import moneystack.http.RouteSupport.Handled
import moneystack.model.budget.*
import moneystack.model.money.{CurrencyCode, FxQuote}
import moneystack.service.budget.*
import resourceserver.http.error.ApiError
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

/**
  * The caller's budget under `/budget`; wallets that others shared, and the caller accepted, are
  * readable but only their owners write.
  */
final class BudgetRoutes(
    defaultCurrency: CurrencyCode,
    money: MoneyService,
    plans: PlanService,
    insights: InsightService
) {

  import BudgetJson.given
  private val support = RouteSupport[BudgetError](BudgetRoutes.failed)
  import support.*

  // ---- query parameters ----

  private def currency(req: Request): IO[Response, CurrencyCode] =
    QueryReader.withDefault(req, "currency", defaultCurrency)(s =>
      CurrencyCode.either(s.toUpperCase)
    )

  private def walletFilter(req: Request): IO[Response, Option[List[WalletId]]] =
    QueryReader
      .all(req, "wallet")(QueryReader.uuid("wallet id", WalletId.assume))
      .map(ws => Option.when(ws.nonEmpty)(ws))

  /**
    * Period, currency and wallet filter, the arguments most insight routes share.
    */
  private def scoped(
      req: Request,
      wallets: Boolean
  ): IO[Response, (Period, CurrencyCode, Option[List[WalletId]])] =
    for {
      ws     <- if (wallets) walletFilter(req) else ZIO.none
      (a, b) <- QueryReader.period(req)
      _      <- ZIO.fail(bad("from must not be after to")).when(a.isAfter(b))
      ccy    <- currency(req)
    } yield (Period(a, b), ccy, ws)

  private def optionalBoolean(req: Request, name: String): IO[Response, Boolean] =
    QueryReader.withDefault(req, name, false)(QueryReader.boolean)

  private def optionalInt(req: Request, name: String, default: Int): IO[Response, Int] =
    QueryReader.withDefault(req, name, default)(QueryReader.int)

  // ---- routes ----

  private val wallets = Routes(
    Method.GET / "budget" / "wallets"  -> handler((_: Request) => run(u => money.wallets(u))),
    Method.POST / "budget" / "wallets" -> handler((req: Request) =>
      withBody[MoneyService.NewWallet, Wallet](req, Status.Created)((u, b) =>
        money.createWallet(u, b)
      )
    ),
    Method.POST / "budget" / "wallets" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          JsonBody
            .read[BudgetJson.ArchiveBody](req)
            .flatMap(b =>
              money.setWalletArchived(u, WalletId.assume(id), b.archived).map(orNotFound)
            )
        )
    ),
    Method.POST / "budget" / "wallets" / uuid("id") / "shares" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          JsonBody
            .read[BudgetJson.ShareBody](req)
            .flatMap(b =>
              money
                .shareWallet(u, WalletId.assume(id), b.userId)
                .mapBoth(refused, _ => Response.status(Status.NoContent))
            )
        )
    ),
    Method.DELETE / "budget" / "wallets" / uuid("id") / "shares" / string("member") ->
      handler((id: UUID, member: String, _: Request) =>
        QueryReader
          .refuseLeft(Subject.either(member))
          .flatMap(other => noContent(u => money.unshareWallet(u, WalletId.assume(id), other)))
      ),
    Method.GET / "budget" / "invitations" -> handler((_: Request) =>
      run(u => money.invitations(u))
    ),
    // To decline, or to leave later: DELETE /budget/wallets/{id}/shares/{own user id}
    Method.POST / "budget" / "invitations" / uuid("id") / "accept" -> handler(
      (id: UUID, _: Request) => noContent(u => money.acceptInvitation(u, WalletId.assume(id)))
    )
  )

  private val catalogue = Routes(
    Method.GET / "budget" / "categories"  -> handler((_: Request) => run(u => money.categories(u))),
    Method.POST / "budget" / "categories" -> handler((req: Request) =>
      withBody[MoneyService.NewCategory, Category](req, Status.Created)((u, b) =>
        money.createCategory(u, b)
      )
    ),
    Method.POST / "budget" / "categories" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          JsonBody
            .read[BudgetJson.ArchiveBody](req)
            .flatMap(b =>
              money.setCategoryArchived(u, CategoryId.assume(id), b.archived).map(orNotFound)
            )
        )
    ),
    Method.PUT / "budget" / "categories" / uuid("id") / "default-tags" -> handler(
      (id: UUID, req: Request) =>
        withBody[BudgetJson.DefaultTagsBody, MoneyService.DefaultTags](req)((u, b) =>
          money.setDefaultTags(u, CategoryId.assume(id), b.tags, b.applyToExisting.getOrElse(false))
        )
    ),
    Method.GET / "budget" / "payees"  -> handler((_: Request) => run(u => money.payees(u))),
    Method.POST / "budget" / "payees" -> handler((req: Request) =>
      withBody[MoneyService.NewPayee, Payee](req, Status.Created)((u, b) => money.createPayee(u, b))
    ),
    Method.GET / "budget" / "tags"  -> handler((_: Request) => run(u => money.tags(u))),
    Method.POST / "budget" / "tags" -> handler((req: Request) =>
      withBody[BudgetJson.TagBody, Tag](req, Status.Created)((u, b) => money.createTag(u, b.name))
    ),
    Method.PUT / "budget" / "tags" / uuid("id") / "target" -> handler((id: UUID, req: Request) =>
      withBody[BudgetJson.TagTargetBody, Tag](req)((u, b) =>
        money.setTagTarget(u, TagId.assume(id), b.targetPct)
      )
    )
  )

  /**
    * The rates that the amounts of every user are converted with, so not for users.
    */
  val sharedRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.PUT / "budget" / "fx-rates" -> handler((req: Request) =>
      withBody[List[FxQuote], Map[String, Int]](req)((_, rs) =>
        money.addRates(rs).map(n => Map("saved" -> n))
      )
    )
  )

  private val transactions = Routes(
    Method.GET / "budget" / "transactions" -> handler((req: Request) =>
      authed(u =>
        for {
          ws  <- walletFilter(req)
          cat <- QueryReader.optional(req, "category")(
                   QueryReader.uuid("category id", CategoryId.assume)
                 )
          q      <- QueryReader.optional(req, "q")(QueryReader.textUpTo(TransactionSearch.MaxLength))
          (a, b) <- QueryReader.period(req)
          l      <- QueryReader.limit(req)
          tags   <- QueryReader.all(req, "tag")(QueryReader.uuid("tag id", TagId.assume))
          not    <- QueryReader.all(req, "excludeTag")(QueryReader.uuid("tag id", TagId.assume))
          min    <- QueryReader.optional(req, "minAmountMinor")(QueryReader.long)
          max    <- QueryReader.optional(req, "maxAmountMinor")(QueryReader.long)
          ccy    <- QueryReader.optional(req, "currency")(s => CurrencyCode.either(s.toUpperCase))
          txs    <- money
                   .transactions(
                     u,
                     MoneyService
                       .Filter(ws.flatMap(_.headOption), cat, q, a, b, l, tags, not, min, max, ccy)
                   )
                   .mapError(refused)
        } yield JsonBody.ok(txs)
      )
    ),
    Method.POST / "budget" / "transactions" -> handler((req: Request) =>
      withBody[MoneyService.NewTransaction, Transaction](req, Status.Created)((u, b) =>
        money.addTransaction(u, b)
      )
    ),
    Method.PUT / "budget" / "transactions" / uuid("id") -> handler((id: UUID, req: Request) =>
      withBody[MoneyService.NewTransaction, Transaction](req)((u, b) =>
        money.updateTransaction(u, TransactionId.assume(id), b)
      )
    ),
    // Bulk: excludes the listed transactions from reports and budgets, or brings them back.
    Method.POST / "budget" / "transactions" / "exclude-from-stats" -> handler((req: Request) =>
      withBody[BudgetJson.ExcludeFromStatsBody, Map[String, Int]](req)((u, b) =>
        money.setExcludeFromStats(u, b.ids, b.excluded).map(n => Map("updated" -> n))
      )
    ),
    Method.DELETE / "budget" / "transactions" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(u => money.deleteTransaction(u, TransactionId.assume(id)))
    )
  )

  private def updated(n: Int): Map[String, Int] = Map("updated" -> n)

  private val reviewAndTransfers = Routes(
    Method.GET / "budget" / "review" -> handler((req: Request) =>
      authed(u => QueryReader.limit(req).flatMap(l => money.review(u, l)).map(JsonBody.ok(_)))
    ),
    Method.POST / "budget" / "review" / "done" -> handler((req: Request) =>
      withBody[BudgetJson.ReviewedBody, Map[String, Int]](req)((u, b) =>
        money.markReviewed(u, b.ids).map(updated)
      )
    ),
    // Bulk: makes the listed expenses transfers to a wallet, and the listed income transfers from it.
    Method.POST / "budget" / "transactions" / "to-transfers" -> handler((req: Request) =>
      withBody[BudgetJson.ToTransfersBody, MoneyService.BulkTransfer](req)((u, b) =>
        money.toTransfers(u, b.ids, b.walletId, b.dryRun.getOrElse(false))
      )
    ),
    Method.POST / "budget" / "transfers" / "link" -> handler((req: Request) =>
      withBody[BudgetJson.TransferPairsBody, MoneyService.LinkedTransfers](req)((u, b) =>
        money.linkTransfers(u, b.pairs)
      )
    ),
    Method.GET / "budget" / "transfers" / "rejected" -> handler((_: Request) =>
      run(u => money.rejectedTransfers(u))
    ),
    Method.POST / "budget" / "transfers" / "rejected" -> handler((req: Request) =>
      withBody[BudgetJson.TransferPairsBody, Map[String, Int]](req)((u, b) =>
        money.rejectTransfers(u, b.pairs).map(updated)
      )
    ),
    Method.DELETE / "budget" / "transfers" / "rejected" / uuid("expense") / uuid("income") ->
      handler((expense: UUID, income: UUID, _: Request) =>
        noContent(u =>
          money.restoreRejected(
            u,
            MoneyService.TransferPair(TransactionId.assume(expense), TransactionId.assume(income))
          )
        )
      )
  )

  private val rules = Routes(
    Method.GET / "budget" / "rules"  -> handler((_: Request) => run(u => money.rules(u))),
    Method.POST / "budget" / "rules" -> handler((req: Request) =>
      withBody[MoneyService.NewRule, Rule](req, Status.Created)((u, b) => money.createRule(u, b))
    ),
    Method.DELETE / "budget" / "rules" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(u => money.deleteRule(u, RuleId.assume(id)))
    )
  )

  private val importsAndTrash = Routes(
    Method.GET / "budget" / "imports"                 -> handler((_: Request) => run(u => money.imports(u))),
    Method.DELETE / "budget" / "imports" / uuid("id") -> handler((id: UUID, _: Request) =>
      run(u => money.undoImport(u, ImportId.assume(id)).map(n => Map("deleted" -> n)))
    ),
    Method.GET / "budget" / "trash"                           -> handler((_: Request) => run(u => money.trash(u))),
    Method.POST / "budget" / "trash" / uuid("id") / "restore" -> handler((id: UUID, _: Request) =>
      run(u => money.restoreTransaction(u, TransactionId.assume(id)))
    ),
    Method.DELETE / "budget" / "trash" -> handler((_: Request) =>
      run(u => money.emptyTrash(u).map(n => Map("deleted" -> n)))
    )
  )

  private def periodStart(s: String): IO[Response, LocalDate] =
    ZIO.fromEither(QueryReader.date(s)).mapError(bad)

  private val budgets = Routes(
    Method.GET / "budget" / "budgets" -> handler((req: Request) =>
      authed(u =>
        QueryReader.asOf(req).flatMap(d => plans.budgets(u, d).mapBoth(refused, JsonBody.ok(_)))
      )
    ),
    Method.POST / "budget" / "budgets" -> handler((req: Request) =>
      withBody[PlanService.NewBudget, Budget](req, Status.Created)((u, b) =>
        plans.createBudget(u, b)
      )
    ),
    Method.DELETE / "budget" / "budgets" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(u => plans.deleteBudget(u, BudgetId.assume(id)))
    ),
    Method.PUT / "budget" / "budgets" / uuid("id") / "periods" / string("start") / "note" ->
      handler((id: UUID, start: String, req: Request) =>
        periodStart(start).flatMap(day =>
          withBody[BudgetJson.PeriodNoteBody, BudgetPeriodMark](req)((u, b) =>
            plans.setPeriodNote(u, BudgetId.assume(id), day, b.note)
          )
        )
      ),
    Method.PUT / "budget" / "budgets" / uuid("id") / "periods" / string(
      "start"
    ) / "rollover-reset" ->
      handler((id: UUID, start: String, req: Request) =>
        periodStart(start).flatMap(day =>
          withBody[BudgetJson.RolloverResetBody, BudgetPeriodMark](req)((u, b) =>
            plans.setRolloverReset(u, BudgetId.assume(id), day, b.reset)
          )
        )
      ),
    Method.GET / "budget" / "budgets" / uuid("id") / "history" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          (QueryReader.asOf(req) <*> optionalInt(req, "periods", 6)).flatMap((d, n) =>
            plans.budgetHistory(u, BudgetId.assume(id), d, n).mapBoth(refused, JsonBody.ok(_))
          )
        )
    ),
    Method.GET / "budget" / "budgets" / uuid("id") / "averages" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          (QueryReader.asOf(req) <*> optionalInt(req, "periods", PlanService.MaxAveragePeriods))
            .flatMap((d, n) =>
              plans.budgetAverages(u, BudgetId.assume(id), d, n).mapBoth(refused, JsonBody.ok(_))
            )
        )
    )
  )

  private val schedules = Routes(
    Method.GET / "budget" / "schedules"  -> handler((_: Request) => run(u => plans.schedules(u))),
    Method.POST / "budget" / "schedules" -> handler((req: Request) =>
      withBody[PlanService.NewSchedule, Schedule](req, Status.Created)((u, b) =>
        plans.createSchedule(u, b)
      )
    ),
    Method.POST / "budget" / "schedules" / "process" -> handler((req: Request) =>
      authed(u =>
        for {
          today <- QueryReader.today
          asOf  <- QueryReader.asOf(req)
          _     <-
            ZIO.fail(bad("asOf is more than a year ahead")).when(asOf.isAfter(today.plusYears(1)))
          n <- plans.processDue(u, asOf)
        } yield JsonBody.ok(Map("recorded" -> n))
      )
    ),
    Method.POST / "budget" / "schedules" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          JsonBody
            .read[BudgetJson.ActiveBody](req)
            .flatMap(b =>
              plans.setScheduleActive(u, ScheduleId.assume(id), b.active).map(orNotFound)
            )
        )
    ),
    Method.POST / "budget" / "schedules" / uuid("id") / "pay" -> handler((id: UUID, req: Request) =>
      withBody[BudgetJson.PayBody, Transaction](req, Status.Created)((u, b) =>
        plans.pay(u, ScheduleId.assume(id), b.date, b.amountMinor)
      )
    ),
    Method.POST / "budget" / "schedules" / uuid("id") / "skip" -> handler((id: UUID, _: Request) =>
      run(u => plans.skip(u, ScheduleId.assume(id)).map(next => Map("nextDue" -> next)))
    ),
    Method.PUT / "budget" / "schedules" / uuid("id") / "next-date" -> handler(
      (id: UUID, req: Request) =>
        withBody[BudgetJson.NextDateBody, Schedule](req)((u, b) =>
          plans.moveNext(u, ScheduleId.assume(id), b.date)
        )
    ),
    // From the first to the last day of this month, unless the caller says otherwise.
    Method.GET / "budget" / "calendar" -> handler((req: Request) =>
      authed(u =>
        for {
          t    <- QueryReader.today
          from <- QueryReader.withDefault(req, "from", t.withDayOfMonth(1))(QueryReader.date)
          to   <-
            QueryReader.withDefault(req, "to", YearMonth.from(from).atEndOfMonth)(QueryReader.date)
          _   <- ZIO.fail(bad("from must not be after to")).when(from.isAfter(to))
          ccy <- currency(req)
          out <- plans.calendar(u, Period(from, to), t, ccy).mapBoth(refused, JsonBody.ok(_))
        } yield out
      )
    ),
    Method.GET / "budget" / "upcoming" -> handler((req: Request) =>
      authed(u =>
        (QueryReader.today <*> optionalInt(req, "days", 30))
          .flatMap((t, days) => plans.upcoming(u, t, days.max(0).min(366)))
          .map(JsonBody.ok(_))
      )
    ),
    Method.GET / "budget" / "subscriptions" / "cost" -> handler((req: Request) =>
      authed(u =>
        (currency(req) <*> QueryReader.today).flatMap((ccy, t) =>
          plans.subscriptionCost(u, ccy, t).mapBoth(refused, JsonBody.ok(_))
        )
      )
    )
  )

  private val objectives = Routes(
    Method.GET / "budget" / "objectives"  -> handler((_: Request) => run(u => plans.objectives(u))),
    Method.POST / "budget" / "objectives" -> handler((req: Request) =>
      withBody[PlanService.NewObjective, Objective](req, Status.Created)((u, b) =>
        plans.createObjective(u, b)
      )
    ),
    Method.POST / "budget" / "objectives" / uuid("id") / "archive" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          JsonBody
            .read[BudgetJson.ArchiveBody](req)
            .flatMap(b =>
              plans.setObjectiveArchived(u, ObjectiveId.assume(id), b.archived).map(orNotFound)
            )
        )
    )
  )

  /**
    * An insight over `scoped` parameters, answered as JSON.
    */
  private def insight[A: JsonEncoder](req: Request, wallets: Boolean = true)(
      io: (Subject, Period, CurrencyCode, Option[List[WalletId]]) => IO[BudgetError, A]
  ): Handled =
    authed(u =>
      scoped(req, wallets).flatMap((p, ccy, ws) =>
        io(u, p, ccy, ws).mapBoth(refused, JsonBody.ok(_))
      )
    )

  private val insightRoutes = Routes(
    Method.GET / "budget" / "insights" / "summary" -> handler((req: Request) =>
      insight(req)((u, p, ccy, ws) => insights.summary(u, p, ccy, ws))
    ),
    Method.GET / "budget" / "insights" / "categories" -> handler((req: Request) =>
      QueryReader
        .withDefault(req, "kind", CategoryKind.Expense)(CategoryKind.parse)
        .flatMap(kind => insight(req)((u, p, ccy, ws) => insights.categories(u, p, kind, ccy, ws)))
    ),
    Method.GET / "budget" / "insights" / "trend" -> handler((req: Request) =>
      QueryReader
        .withDefault(req, "bucket", Bucket.Month)(Bucket.parse)
        .flatMap(bucket => insight(req)((u, p, ccy, ws) => insights.trend(u, p, bucket, ccy, ws)))
    ),
    // These take no wallet filter; they ignore a `wallet` parameter.
    Method.GET / "budget" / "insights" / "compare" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => insights.compare(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "cashflow" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => insights.cashflow(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "balances" -> handler((req: Request) =>
      authed(u =>
        (QueryReader.asOf(req) <*> currency(req)).flatMap((d, ccy) =>
          insights.balances(u, d, ccy).mapBoth(refused, JsonBody.ok(_))
        )
      )
    ),
    Method.GET / "budget" / "insights" / "balance-history" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => insights.balanceHistory(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "streak" -> handler((_: Request) =>
      authed(u => QueryReader.today.flatMap(insights.streak(u, _)).map(JsonBody.ok(_)))
    ),
    Method.GET / "budget" / "insights" / "tags" -> handler((req: Request) =>
      (QueryReader.all(req, "tag")(QueryReader.uuid("tag id", TagId.assume)) <*> optionalBoolean(
        req,
        "transfers"
      )).flatMap((tags, tr) =>
        insight(req, wallets = false)((u, p, ccy, _) => insights.tags(u, p, tags, ccy, tr))
      )
    ),
    Method.GET / "budget" / "insights" / "unbudgeted" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => plans.unbudgeted(u, p, ccy))
    ),
    Method.GET / "budget" / "insights" / "recap" -> handler((req: Request) =>
      authed(u =>
        for {
          t     <- QueryReader.today
          month <-
            QueryReader.withDefault(req, "month", YearMonth.from(t))(s =>
              Try(YearMonth.parse(s)).toOption.toRight(s"invalid month: $s (expected YYYY-MM)")
            )
          ccy <- currency(req)
          out <- insights.recap(u, month, ccy).mapBoth(refused, JsonBody.ok(_))
        } yield out
      )
    )
  )

  /**
    * What loads a large part of the user's transactions into memory or calculates for long, so the
    * server works on only a few of these at once for all users together.
    */
  val heavyRoutes: Routes[AccessTokenClaims, Response] = Routes(
    Method.POST / "budget" / "wallets" / uuid("id") / "import" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          for {
            dry  <- optionalBoolean(req, "dryRun")
            body <- text(req)
            out  <-
              money.importCsv(u, WalletId.assume(id), body, dry).mapBoth(refused, JsonBody.ok(_))
          } yield out
        )
    ),
    Method.GET / "budget" / "export" -> handler((req: Request) =>
      authed(u =>
        QueryReader
          .period(req)
          .flatMap((a, b) => money.exportCsv(u, a, b).mapError(refused))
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
      authed(u =>
        for {
          (a, b) <- QueryReader.period(req)
          score  <- optionalInt(req, "minScore", 0)
          l      <- QueryReader.limit(req)
          out    <- money.transferSuggestions(u, Period(a, b), score, l)
        } yield JsonBody.ok(out)
      )
    ),
    Method.POST / "budget" / "rules" / uuid("id") / "run" -> handler((id: UUID, req: Request) =>
      authed(u =>
        optionalBoolean(req, "apply").flatMap(apply =>
          money.runRuleOnHistory(u, RuleId.assume(id), apply).mapBoth(refused, JsonBody.ok(_))
        )
      )
    ),
    Method.GET / "budget" / "budgets" / uuid("id") / "transactions" -> handler(
      (id: UUID, req: Request) =>
        authed(u =>
          QueryReader
            .asOf(req)
            .flatMap(d =>
              plans.budgetTransactions(u, BudgetId.assume(id), d).mapBoth(refused, JsonBody.ok(_))
            )
        )
    ),
    Method.GET / "budget" / "insights" / "unbudgeted" / "transactions" -> handler((req: Request) =>
      insight(req, wallets = false)((u, p, ccy, _) => plans.unbudgetedTransactions(u, p, ccy))
    )
  )

  /**
    * The others, without `heavyRoutes` and `sharedRoutes`.
    */
  val routes: Routes[AccessTokenClaims, Response] =
    wallets ++ catalogue ++ transactions ++ reviewAndTransfers ++ rules ++ importsAndTrash ++ budgets ++ schedules ++ objectives ++
      insightRoutes

}

object BudgetRoutes {

  /**
    * No `case _`: a new error does not compile until it has an answer. None of them hold anything
    * internal.
    */
  private def failed(error: BudgetError): ApiError = {
    import BudgetError.*
    error match {
      case WalletNotFound(_) | CategoryNotFound(_) | PayeeNotFound(_) | TagNotFound(_) |
          TransactionNotFound(_) | BudgetNotFound(_) | ScheduleNotFound(_) | ObjectiveNotFound(_) |
          RuleNotFound(_) | ImportNotFound(_) =>
        ApiError.Missing(error.toString)
      case ReadOnlyWallet(_) => ApiError.Forbidden(error.toString)
      case ScheduleFinished(_) | AlreadyRecorded(_, _) | RestoreBlocked(_) | TooManyInvitations |
          TooManySharedWallets =>
        ApiError.Conflict(error.toString)
      case ImportFailed(errors)             => ApiError.Invalid(errors.mkString("; "))
      case Invalid(_) | MissingFxRate(_, _) => ApiError.Invalid(error.toString)
    }
  }

}
