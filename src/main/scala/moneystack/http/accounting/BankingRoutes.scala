package moneystack.http.accounting

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.{JsonBody, QueryReader}
import moneystack.model.accounting.*
import moneystack.service.accounting.BankingService
import resourceserver.model.token.AccessTokenClaims

/**
  * Bank rules and the bank feed.
  */
final class BankingRoutes(banking: BankingService) {

  import AccountingJson.given

  private val support = AccountingRoutes.support
  import support.*

  private val rules = Routes(
    Method.GET / "accountant" / "banking" / "rules" -> handler((_: Request) =>
      run(_ => banking.rules)
    ),
    Method.POST / "accountant" / "banking" / "rules" -> handler((req: Request) =>
      withBody[BankingService.NewRule, BankRule](req, Status.Created)((_, body) =>
        banking.createRule(body)
      )
    ),
    Method.POST / "accountant" / "banking" / "rules" / "run" -> handler((_: Request) =>
      run(user => banking.runRules(user))
    ),
    Method.POST / "accountant" / "banking" / "rules" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        authed(_ =>
          JsonBody
            .read[AccountingJson.ActiveBody](req)
            .flatMap(body =>
              banking
                .setRuleActive(BankRuleId.assume(id), body.active)
                .map(found => Response.status(if (found) Status.NoContent else Status.NotFound))
            )
        )
    )
  )

  private def transaction(id: UUID) = BankTransactionId.assume(id)

  private val feed = Routes(
    Method.POST / "accountant" / "banking" / "accounts" / uuid("id") / "transactions" -> handler(
      (id: UUID, req: Request) =>
        withBody[List[BankingService.NewTransaction], BankingService.ImportResult](req)(
          (user, rows) => banking.importTransactions(AccountId.assume(id), rows, user)
        )
    ),
    Method.GET / "accountant" / "banking" / "transactions" -> handler((req: Request) =>
      authed(_ =>
        for {
          account <-
            QueryReader.optional(req, "account")(QueryReader.uuid("account id", AccountId.assume))
          status       <- QueryReader.optional(req, "status")(BankTxStatus.parse)
          limit        <- QueryReader.limit(req)
          transactions <- banking.transactions(account, status, limit)
        } yield JsonBody.ok(transactions)
      )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "categorize" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.CategorizeBody, BankTransaction](req)((user, body) =>
          banking.categorize(transaction(id), body.accountId, body.contactId, user)
        )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid(
      "id"
    ) / "uncategorize" -> handler((id: UUID, _: Request) =>
      authed(user => reply(banking.uncategorize(transaction(id), user)))
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "exclude" -> handler(
      (id: UUID, _: Request) => authed(_ => reply(banking.exclude(transaction(id))))
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "restore" -> handler(
      (id: UUID, _: Request) => authed(_ => reply(banking.restore(transaction(id))))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] = rules ++ feed

}
