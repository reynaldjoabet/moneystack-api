package moneystack.http.accounting

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.{JsonBody, QueryReader}
import moneystack.model.accounting.*
import moneystack.model.money.CurrencyCode
import moneystack.service.accounting.LedgerService
import resourceserver.model.token.AccessTokenClaims

/**
  * Chart of accounts, journal, exchange rates, period lock, and the core statements.
  */
final class LedgerRoutes(ledger: LedgerService) {

  import AccountingJson.given

  private val support = AccountingRoutes.support
  import support.*

  private val accounts = Routes(
    Method.GET / "accountant" / "ledger" / "accounts" -> handler((_: Request) =>
      run(_ => ledger.accounts)
    ),
    Method.POST / "accountant" / "ledger" / "accounts" -> handler((req: Request) =>
      withBody[AccountingJson.CreateAccountBody, Account](req, Status.Created)((_, body) =>
        ledger.createAccount(
          LedgerService
            .NewAccount(body.code, body.name, body.accountType, body.currency, body.parentId)
        )
      )
    ),
    Method.POST / "accountant" / "ledger" / "accounts" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        authed(_ =>
          JsonBody
            .read[AccountingJson.ActiveBody](req)
            .flatMap(body => ledger.setActive(AccountId.assume(id), body.active).map(orNotFound))
        )
    )
  )

  private val journal = Routes(
    Method.GET / "accountant" / "ledger" / "entries" -> handler((req: Request) =>
      authed(_ =>
        for {
          (from, to) <- QueryReader.period(req)
          limit      <- QueryReader.limit(req)
          entries    <- ledger.entries(from, to, limit)
        } yield JsonBody.ok(entries)
      )
    ),
    Method.GET / "accountant" / "ledger" / "entries" / uuid("id") -> handler(
      (id: UUID, _: Request) => authed(_ => ledger.entry(JournalEntryId.assume(id)).map(orNotFound))
    ),
    Method.POST / "accountant" / "ledger" / "entries" -> handler((req: Request) =>
      withBody[AccountingJson.PostJournalBody, JournalEntry](req, Status.Created)((user, body) =>
        ledger.post(
          LedgerService.Draft(
            body.date,
            body.reference,
            body.memo,
            body.currency,
            body.exchangeRate,
            body.lines
          ),
          user
        )
      )
    ),
    Method.POST / "accountant" / "ledger" / "entries" / uuid("id") / "reverse" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.DateBody, JournalEntry](req, Status.Created)((user, body) =>
          ledger.reverse(JournalEntryId.assume(id), body.date, user)
        )
    )
  )

  private val rates = Routes(
    Method.PUT / "accountant" / "ledger" / "rates" -> handler((req: Request) =>
      authed(_ =>
        JsonBody
          .read[AccountingJson.SetRateBody](req)
          .flatMap(body =>
            ledger
              .setRate(FxRate(body.currency, body.date, body.rate))
              .as(Response.status(Status.NoContent))
          )
      )
    ),
    Method.GET / "accountant" / "ledger" / "rates" / string("currency") -> handler(
      (currency: String, _: Request) =>
        authed(_ =>
          ZIO
            .fromEither(CurrencyCode.either(currency))
            .mapError(QueryReader.bad)
            .flatMap(c => ledger.rates(c).map(JsonBody.ok(_)))
        )
    )
  )

  private val lock = Routes(
    Method.GET / "accountant" / "ledger" / "lock" -> handler((_: Request) =>
      authed(_ => ledger.lock.map(_.fold(Response.status(Status.NoContent))(JsonBody.ok(_))))
    ),
    Method.PUT / "accountant" / "ledger" / "lock" -> handler((req: Request) =>
      authed(user =>
        JsonBody.read[AccountingJson.SetLockBody](req).flatMap { b =>
          (b.unlockFrom, b.unlockTo) match {
            case (Some(f), Some(t)) if f.isAfter(t) =>
              ZIO.fail(QueryReader.bad("unlockFrom must not be after unlockTo"))
            case (Some(_), None) | (None, Some(_)) =>
              ZIO.fail(QueryReader.bad("unlockFrom and unlockTo must be given together"))
            case _ =>
              for {
                now  <- Clock.instant
                limit = LedgerLock(b.lockThrough, b.unlockFrom, b.unlockTo, b.reason, user, now)
                _    <- ledger.setLock(limit)
              } yield JsonBody.ok(limit)
          }
        }
      )
    ),
    Method.DELETE / "accountant" / "ledger" / "lock" -> handler((_: Request) =>
      authed(_ => ledger.clearLock.as(Response.status(Status.NoContent)))
    )
  )

  private val statements = Routes(
    Method.GET / "accountant" / "reports" / "trial-balance" -> handler((req: Request) =>
      authed(_ => QueryReader.asOf(req).flatMap(ledger.trialBalance).map(JsonBody.ok(_)))
    ),
    Method.GET / "accountant" / "reports" / "balance-sheet" -> handler((req: Request) =>
      authed(_ => QueryReader.asOf(req).flatMap(ledger.balanceSheet).map(JsonBody.ok(_)))
    ),
    Method.GET / "accountant" / "reports" / "profit-and-loss" -> handler((req: Request) =>
      authed(_ => QueryReader.period(req).flatMap((f, t) => reply(ledger.profitAndLoss(f, t))))
    ),
    // `from` defaults to the first of this month here, not of the year.
    Method.GET / "accountant" / "reports" / "general-ledger" -> handler((req: Request) =>
      authed(_ =>
        for {
          today   <- QueryReader.today
          from    <- QueryReader.withDefault(req, "from", today.withDayOfMonth(1))(QueryReader.date)
          to      <- QueryReader.withDefault(req, "to", today)(QueryReader.date)
          account <-
            QueryReader.optional(req, "account")(QueryReader.uuid("account id", AccountId.assume))
          out <- reply(ledger.generalLedger(from, to, account))
        } yield out
      )
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    accounts ++ journal ++ rates ++ lock ++ statements

}
