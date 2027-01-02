package moneystack.http.routes.budget

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.budget.{given, *}
import moneystack.http.request.QueryReader
import moneystack.http.response.budget.given
import moneystack.http.response.JsonResponse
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
    money: MoneyService
) {

  import budgetHandlerSupport.*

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
                              TransactionFilter(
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
        } yield JsonResponse.ok(transactions)
      )
    ),
    Method.POST / "budget" / "transactions" -> handler((req: Request) =>
      withJsonBody[SaveTransactionRequest, Transaction](req, Status.Created)(
        (user, saveTransactionRequest) =>
          money.addTransaction(user, saveTransactionRequest.toSaveTransaction)
      )
    ),
    Method.PUT / "budget" / "transactions" / uuid("id") -> handler((id: UUID, req: Request) =>
      withJsonBody[SaveTransactionRequest, Transaction](req)((user, saveTransactionRequest) =>
        money.updateTransaction(
          user,
          TransactionId.assume(id),
          saveTransactionRequest.toSaveTransaction
        )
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
                .mapBoth(errorResponse, JsonResponse.ok(_))
            )
        )
    ),
    Method.POST / "budget" / "transactions" / "exclude-from-stats" -> handler((req: Request) =>
      withJsonBody[SetTransactionStatsExclusionRequest, Map[String, Int]](req)(
        (user, setTransactionStatsExclusionRequest) =>
          money
            .setExcludeFromStats(
              user,
              setTransactionStatsExclusionRequest.ids,
              setTransactionStatsExclusionRequest.excluded
            )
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
        QueryReader.limit(req).flatMap(l => money.review(user, l)).map(JsonResponse.ok(_))
      )
    ),
    Method.POST / "budget" / "review" / "done" -> handler((req: Request) =>
      withJsonBody[MarkTransactionsReviewedRequest, Map[String, Int]](req)(
        (user, markTransactionsReviewedRequest) =>
          money.markReviewed(user, markTransactionsReviewedRequest.ids).map(updatedCount)
      )
    ),
    Method.POST / "budget" / "transactions" / "to-transfers" -> handler((req: Request) =>
      withJsonBody[ConvertToTransfersRequest, BulkTransfer](req)(
        (user, convertToTransfersRequest) =>
          money.convertToTransfers(
            user,
            convertToTransfersRequest.ids,
            convertToTransfersRequest.budgetAccountId,
            convertToTransfersRequest.dryRun.getOrElse(false)
          )
      )
    ),
    Method.POST / "budget" / "transfers" / "link" -> handler((req: Request) =>
      withJsonBody[ReviewTransferPairsRequest, LinkedTransfers](req)(
        (user, reviewTransferPairsRequest) =>
          money.linkTransfers(user, reviewTransferPairsRequest.pairs)
      )
    ),
    Method.GET / "budget" / "transfers" / "rejected" -> handler((_: Request) =>
      respond(user => money.rejectedTransfers(user))
    ),
    Method.POST / "budget" / "transfers" / "rejected" -> handler((req: Request) =>
      withJsonBody[ReviewTransferPairsRequest, Map[String, Int]](req)(
        (user, reviewTransferPairsRequest) =>
          money.rejectTransfers(user, reviewTransferPairsRequest.pairs).map(updatedCount)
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
      withJsonBody[CreateRuleRequest, Rule](req, Status.Created)((user, createRuleRequest) =>
        money.createRule(user, createRuleRequest.toNewRule)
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
            body      <- readTextBody(req)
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
                .mapBoth(errorResponse, JsonResponse.ok(_))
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
        } yield JsonResponse.ok(foundTransferMatches)
      )
    ),
    Method.POST / "budget" / "rules" / uuid("id") / "run" -> handler((id: UUID, req: Request) =>
      withUser(user =>
        optionalBoolean(req, "apply").flatMap(apply =>
          money
            .runRuleOnHistory(user, RuleId.assume(id), apply)
            .mapBoth(errorResponse, JsonResponse.ok(_))
        )
      )
    )
  )

}
