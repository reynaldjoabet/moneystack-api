package moneystack.http.routes.accounting

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{ActiveBody, QueryReader}
import moneystack.http.request.accounting.{given, *}
import moneystack.http.response.accounting.{ImportResult, given}
import moneystack.http.JsonBody
import moneystack.model.accounting.*
import moneystack.service.accounting.BankingService
import resourceserver.model.token.AccessTokenClaims

/**
  * Bank rules and the bank feed.
  */
final class BankingRoutes(banking: BankingService) {

  private val support = AccountingRoutes.support
  import support.*

  private val rules = Routes(
    Method.GET / "accountant" / "banking" / "rules" -> handler((_: Request) =>
      respond(_ => banking.rules)
    ),
    Method.POST / "accountant" / "banking" / "rules" -> handler((req: Request) =>
      withBody[NewBankRule, BankRule](req, Status.Created)((_, newBankRule) =>
        banking.createRule(newBankRule)
      )
    ),
    Method.POST / "accountant" / "banking" / "rules" / "run" -> handler((_: Request) =>
      respond(user => banking.runRules(user))
    ),
    Method.POST / "accountant" / "banking" / "rules" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(_ =>
          JsonBody
            .read[ActiveBody](req)
            .flatMap(activeBody =>
              banking
                .setRuleActive(BankRuleId.assume(id), activeBody.active)
                .map(found => Response.status(if (found) Status.NoContent else Status.NotFound))
            )
        )
    )
  )

  private def transaction(id: UUID) = BankTransactionId.assume(id)

  private val feed = Routes(
    Method.POST / "accountant" / "banking" / "accounts" / uuid("id") / "transactions" -> handler(
      (id: UUID, req: Request) =>
        withBody[List[NewBankTransaction], ImportResult](req)((user, rows) =>
          banking.importTransactions(LedgerAccountId.assume(id), rows, user)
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
        } yield JsonBody.ok(bankTransactions)
      )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "categorize" -> handler(
      (id: UUID, req: Request) =>
        withBody[CategorizeBody, BankTransaction](req)((user, categorizeBody) =>
          banking
            .categorize(transaction(id), categorizeBody.accountId, categorizeBody.contactId, user)
        )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid(
      "id"
    ) / "uncategorize" -> handler((id: UUID, _: Request) =>
      withUser(user => responseOf(banking.uncategorize(transaction(id), user)))
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "exclude" -> handler(
      (id: UUID, _: Request) => withUser(_ => responseOf(banking.exclude(transaction(id))))
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "restore" -> handler(
      (id: UUID, _: Request) => withUser(_ => responseOf(banking.restore(transaction(id))))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] = rules ++ feed

}
