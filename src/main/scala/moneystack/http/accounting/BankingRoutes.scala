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
      withBody[BankingService.NewRule, BankRule](req, Status.Created)((_, b) =>
        banking.createRule(b)
      )
    ),
    Method.POST / "accountant" / "banking" / "rules" / "run" -> handler((_: Request) =>
      run(u => banking.runRules(u))
    ),
    Method.POST / "accountant" / "banking" / "rules" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        authed(_ =>
          JsonBody
            .read[AccountingJson.ActiveBody](req)
            .flatMap(b =>
              banking
                .setRuleActive(BankRuleId.assume(id), b.active)
                .map(found => Response.status(if (found) Status.NoContent else Status.NotFound))
            )
        )
    )
  )

  private def transaction(id: UUID) = BankTransactionId.assume(id)

  private val feed = Routes(
    Method.POST / "accountant" / "banking" / "accounts" / uuid("id") / "transactions" -> handler(
      (id: UUID, req: Request) =>
        withBody[List[BankingService.NewTransaction], BankingService.ImportResult](req)((u, rows) =>
          banking.importTransactions(AccountId.assume(id), rows, u)
        )
    ),
    Method.GET / "accountant" / "banking" / "transactions" -> handler((req: Request) =>
      authed(_ =>
        for {
          account <-
            QueryReader.optional(req, "account")(QueryReader.uuid("account id", AccountId.assume))
          status <- QueryReader.optional(req, "status")(BankTxStatus.parse)
          n      <- QueryReader.limit(req)
          txs    <- banking.transactions(account, status, n)
        } yield JsonBody.ok(txs)
      )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid("id") / "categorize" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.CategorizeBody, BankTransaction](req)((u, b) =>
          banking.categorize(transaction(id), b.accountId, b.contactId, u)
        )
    ),
    Method.POST / "accountant" / "banking" / "transactions" / uuid(
      "id"
    ) / "uncategorize" -> handler((id: UUID, _: Request) =>
      authed(u => reply(banking.uncategorize(transaction(id), u)))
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
