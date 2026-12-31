package moneystack.http.routes.budget

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.budget.{given, *}
import moneystack.http.request.QueryReader
import moneystack.http.response.budget.{BulkTransfer, LinkedTransfers, given}
import moneystack.http.JsonBody
import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Period
import moneystack.service.budget.MoneyService
import resourceserver.model.token.AccessTokenClaims

/**
  * Budget transactions, review queue, transfer linking, automation rules, trash, and statement
  * import/export.
  */
private[budget] final class BudgetTransactionRoutes(
    helpers: BudgetRouteHelpers,
    money: MoneyService
) {

  import helpers.*
  import helpers.support.*

  private def updatedCount(n: Int): Map[String, Int] = Map("updated" -> n)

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
                              Filter(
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
      withBody[NewTransaction, Transaction](req, Status.Created)((user, newTransaction) =>
        money.addTransaction(user, newTransaction)
      )
    ),
    Method.PUT / "budget" / "transactions" / uuid("id") -> handler((id: UUID, req: Request) =>
      withBody[NewTransaction, Transaction](req)((user, newTransaction) =>
        money.updateTransaction(user, TransactionId.assume(id), newTransaction)
      )
    ),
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
    Method.POST / "budget" / "transactions" / "to-transfers" -> handler((req: Request) =>
      withBody[ToTransfersBody, BulkTransfer](req)((user, toTransfersBody) =>
        money.convertToTransfers(
          user,
          toTransfersBody.ids,
          toTransfersBody.budgetAccountId,
          toTransfersBody.dryRun.getOrElse(false)
        )
      )
    ),
    Method.POST / "budget" / "transfers" / "link" -> handler((req: Request) =>
      withBody[TransferPairsBody, LinkedTransfers](req)((user, transferPairsBody) =>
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
            TransferPair(TransactionId.assume(expense), TransactionId.assume(income))
          )
        )
      )
  )

  private val rules = Routes(
    Method.GET / "budget" / "rules"  -> handler((_: Request) => respond(user => money.rules(user))),
    Method.POST / "budget" / "rules" -> handler((req: Request) =>
      withBody[NewRule, Rule](req, Status.Created)((user, newRule) =>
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

  val routes: Routes[AccessTokenClaims, Response] =
    transactions ++ reviewAndTransfers ++ rules ++ importsAndTrash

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
    Method.POST / "budget" / "rules" / uuid("id") / "run" -> handler((id: UUID, req: Request) =>
      withUser(user =>
        optionalBoolean(req, "apply").flatMap(apply =>
          money
            .runRuleOnHistory(user, RuleId.assume(id), apply)
            .mapBoth(errorResponse, JsonBody.ok(_))
        )
      )
    )
  )

}
