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
import moneystack.model.money.CurrencyCode
import moneystack.service.accounting.LedgerService
import resourceserver.model.token.AccessTokenClaims

/**
  * Chart of accounts, journal, exchange rates, period lock, and the core statements.
  */
final class LedgerRoutes(ledger: LedgerService) {

  import accountingHandlerSupport.*

  private val accounts = Routes(
    Method.GET / "accountant" / "ledger" / "accounts" -> handler((_: Request) =>
      respond(_ => ledger.accounts)
    ),
    Method.POST / "accountant" / "ledger" / "accounts" -> handler((req: Request) =>
      withJsonBody[CreateLedgerAccountRequest, LedgerAccount](req, Status.Created)(
        (_, createLedgerAccountRequest) =>
          ledger.createLedgerAccount(createLedgerAccountRequest.toNewLedgerAccount)
      )
    ),
    Method.POST / "accountant" / "ledger" / "accounts" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(_ =>
          JsonBodyReader
            .read[SetActiveRequest](req)
            .flatMap(setActiveRequest =>
              ledger.setActive(LedgerAccountId.assume(id), setActiveRequest.active).map(orNotFound)
            )
        )
    )
  )

  private val journal = Routes(
    Method.GET / "accountant" / "ledger" / "entries" -> handler((req: Request) =>
      withUser(_ =>
        for {
          (from, to)     <- QueryReader.period(req)
          limit          <- QueryReader.limit(req)
          journalEntries <- ledger.entries(from, to, limit)
        } yield JsonResponse.ok(journalEntries)
      )
    ),
    Method.GET / "accountant" / "ledger" / "entries" / uuid("id") -> handler(
      (id: UUID, _: Request) =>
        withUser(_ => ledger.entry(JournalEntryId.assume(id)).map(orNotFound))
    ),
    Method.POST / "accountant" / "ledger" / "entries" -> handler((req: Request) =>
      withJsonBody[PostJournalEntryRequest, JournalEntry](req, Status.Created)(
        (user, postJournalEntryRequest) =>
          ledger.post(postJournalEntryRequest.toNewJournalEntry, user)
      )
    ),
    Method.POST / "accountant" / "ledger" / "entries" / uuid("id") / "reverse" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[ReversePostingRequest, JournalEntry](req, Status.Created)(
          (user, reversePostingRequest) =>
            ledger.reverse(JournalEntryId.assume(id), reversePostingRequest.date, user)
        )
    )
  )

  private val rates = Routes(
    Method.PUT / "accountant" / "ledger" / "rates" -> handler((req: Request) =>
      withUser(_ =>
        JsonBodyReader
          .read[SetExchangeRateRequest](req)
          .flatMap(setExchangeRateRequest =>
            ledger
              .setRate(
                FxRate(
                  setExchangeRateRequest.currency,
                  setExchangeRateRequest.date,
                  setExchangeRateRequest.rate
                )
              )
              .as(Response.status(Status.NoContent))
          )
      )
    ),
    Method.GET / "accountant" / "ledger" / "rates" / string("currency") -> handler(
      (currency: String, _: Request) =>
        withUser(_ =>
          ZIO
            .fromEither(CurrencyCode.either(currency))
            .mapError(QueryReader.badRequest)
            .flatMap(c => ledger.rates(c).map(JsonResponse.ok(_)))
        )
    )
  )

  private val lock = Routes(
    Method.GET / "accountant" / "ledger" / "lock" -> handler((_: Request) =>
      withUser(_ => ledger.lock.map(_.fold(Response.status(Status.NoContent))(JsonResponse.ok(_))))
    ),
    Method.PUT / "accountant" / "ledger" / "lock" -> handler((req: Request) =>
      withUser(user =>
        JsonBodyReader.read[SetLedgerLockRequest](req).flatMap { setLedgerLockRequest =>
          (setLedgerLockRequest.unlockFrom, setLedgerLockRequest.unlockTo) match {
            case (Some(f), Some(t)) if f.isAfter(t) =>
              ZIO.fail(QueryReader.badRequest("unlockFrom must not be after unlockTo"))
            case (Some(_), None) | (None, Some(_)) =>
              ZIO.fail(QueryReader.badRequest("unlockFrom and unlockTo must be given together"))
            case _ =>
              for {
                now        <- Clock.instant
                ledgerLock <-
                  ledger.setLock(
                    LedgerLock(
                      setLedgerLockRequest.lockThrough,
                      setLedgerLockRequest.unlockFrom,
                      setLedgerLockRequest.unlockTo,
                      setLedgerLockRequest.reason,
                      user,
                      now
                    )
                  )
              } yield JsonResponse.ok(ledgerLock)
          }
        }
      )
    ),
    Method.DELETE / "accountant" / "ledger" / "lock" -> handler((_: Request) =>
      withUser(_ => ledger.clearLock.as(Response.status(Status.NoContent)))
    )
  )

  private val statements = Routes(
    Method.GET / "accountant" / "reports" / "trial-balance" -> handler((req: Request) =>
      withUser(_ => QueryReader.asOf(req).flatMap(ledger.trialBalance).map(JsonResponse.ok(_)))
    ),
    Method.GET / "accountant" / "reports" / "balance-sheet" -> handler((req: Request) =>
      withUser(_ => QueryReader.asOf(req).flatMap(ledger.balanceSheet).map(JsonResponse.ok(_)))
    ),
    Method.GET / "accountant" / "reports" / "profit-and-loss" -> handler((req: Request) =>
      withUser(_ =>
        QueryReader.period(req).flatMap((f, t) => toResponse(ledger.profitAndLoss(f, t)))
      )
    ),
    // `from` defaults to the first of this month here, not of the year.
    Method.GET / "accountant" / "reports" / "general-ledger" -> handler((req: Request) =>
      withUser(_ =>
        for {
          today           <- QueryReader.today
          from            <- QueryReader.withDefault(req, "from", today.withDayOfMonth(1))(QueryReader.date)
          to              <- QueryReader.withDefault(req, "to", today)(QueryReader.date)
          ledgerAccountId <-
            QueryReader.optional(req, "account")(
              QueryReader.uuid("account id", LedgerAccountId.assume)
            )
          out <- toResponse(ledger.generalLedger(from, to, ledgerAccountId))
        } yield out
      )
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    accounts ++ journal ++ rates ++ lock ++ statements

}
