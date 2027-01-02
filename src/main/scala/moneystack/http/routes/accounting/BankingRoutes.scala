package moneystack.http.routes.accounting

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{QueryReader, SetActiveRequest}
import moneystack.http.request.accounting.{given, *}
import moneystack.http.request.JsonBodyReader
import moneystack.http.response.accounting.given
import moneystack.http.response.JsonResponse
import moneystack.model.accounting.*
import moneystack.service.accounting.BankingService
import resourceserver.model.token.AccessTokenClaims

/**
  * Bank rules and the bank feed.
  */
final class BankingRoutes(banking: BankingService) {

  import accountingHandlerSupport.*

  private val rules = Routes(
    Method.GET / "accountant" / "banking" / "rules" -> handler((_: Request) =>
      respond(_ => banking.rules)
    ),
    Method.POST / "accountant" / "banking" / "rules" -> handler((req: Request) =>
      withJsonBody[CreateBankRuleRequest, BankRule](req, Status.Created)(
        (_, createBankRuleRequest) => banking.createRule(createBankRuleRequest.toNewBankRule)
      )
    ),
    Method.POST / "accountant" / "banking" / "rules" / "run" -> handler((_: Request) =>
      respond(user => banking.runRules(user))
    ),
    Method.POST / "accountant" / "banking" / "rules" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(_ =>
          JsonBodyReader
            .read[SetActiveRequest](req)
            .flatMap(setActiveRequest =>
              banking
                .setRuleActive(BankRuleId.assume(id), setActiveRequest.active)
                .map(found => Response.status(if (found) Status.NoContent else Status.NotFound))
            )
        )
    )
  )

  private def transaction(id: UUID) = BankTransactionId.assume(id)

  private val feed = Routes(
    Method.POST / "accountant" / "banking" / "accounts" / uuid("id") / "transactions" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[ImportBankTransactionsRequest, BankTransactionImportReport](req)(
          (user, body) =>
            banking.importTransactions(LedgerAccountId.assume(id), body.transactions, user)
        )
    ),
    Method.GET / "accountant" / "banking" / "transactions" -> handler((req: Request) =>
      withUser(_ =>
        for {
          ledgerAccountId <-
            QueryReader.optional(req, "account")(
              QueryReader.uuid("account id", LedgerAccountId.assume)
            )
          bankTransactionStatus <- QueryReader.optional(req, "status")(BankTransactionStatus.parse)
          limit                 <- QueryReader.limit(req)
          bankTransactions      <- banking.transactions(ledgerAccountId, bankTransactionStatus, limit)
        } yield JsonResponse.ok(bankTransactions)
      )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "categorize" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[CategorizeBankTransactionRequest, BankTransaction](req)(
          (user, categorizeBankTransactionRequest) =>
            banking
              .categorize(
                transaction(id),
                categorizeBankTransactionRequest.accountId,
                categorizeBankTransactionRequest.contactId,
                user
              )
        )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid(
      "id"
    ) / "uncategorize" -> handler((id: UUID, _: Request) =>
      withUser(user => toResponse(banking.uncategorize(transaction(id), user)))
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "exclude" -> handler(
      (id: UUID, _: Request) => withUser(_ => toResponse(banking.exclude(transaction(id))))
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "restore" -> handler(
      (id: UUID, _: Request) => withUser(_ => toResponse(banking.restore(transaction(id))))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] = rules ++ feed

}
