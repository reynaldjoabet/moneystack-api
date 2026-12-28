package moneystack.http.accounting

import zio.*
import zio.http.*

import moneystack.http.RouteSupport
import moneystack.model.accounting.LedgerError
import moneystack.repository.accounting.AccountantRepository
import moneystack.service.accounting.*
import resourceserver.http.error.ApiError
import resourceserver.model.token.AccessTokenClaims

/**
  * Every route of the ledger, under `/accountant`. The ledger is that of the company and not of one
  * user, so nobody owns a row in it. Instead the user has to be one of its accountants: the scope
  * only says what the app may do.
  */
final class AccountingRoutes(
    accountants: AccountantRepository,
    ledger: LedgerService,
    catalog: CatalogService,
    trade: TradeService,
    banking: BankingService,
    workflow: WorkflowService,
    cash: CashService
) {

  private val onlyAccountants: ZIO[AccessTokenClaims, Response, Unit] =
    ZIO.serviceWithZIO[AccessTokenClaims](claims =>
      ZIO
        .fail(ApiError.Forbidden("You are not an accountant of this company").response)
        .unlessZIO(accountants.contains(claims.sub))
        .unit
    )

  val routes: Routes[AccessTokenClaims, Response] =
    (LedgerRoutes(ledger).routes ++ TradeRoutes(catalog, trade).routes ++
      BankingRoutes(banking).routes ++ WorkflowRoutes(workflow, cash).routes)
      // Around all of them, so that a new route cannot forget it
      .transform(handler =>
        Handler.scoped[AccessTokenClaims](
          Handler.fromFunctionZIO[Request](request => onlyAccountants *> handler(request))
        )
      )

}

object AccountingRoutes {

  private[accounting] def support: RouteSupport[LedgerError] = RouteSupport[LedgerError](failed)

  /**
    * No `case _`: a new error does not compile until it has an answer. None of them hold anything
    * internal.
    */
  private def failed(ledgerError: LedgerError): ApiError = {
    import LedgerError.*
    ledgerError match {
      case EntryNotFound(_) | DocumentNotFound(_) | SettlementNotFound(_) | BankTransactionNotFound(
            _
          ) | DraftNotFound(_) | RecurringDocumentNotFound(_) | ReconciliationNotFound(_) =>
        ApiError.Missing(ledgerError.toString)
      case PeriodLocked(_, _) | AlreadyReversed(_, _) | DuplicateAccountCode(_) |
          DuplicateCode(_, _) | DuplicatePosting(_, _) | AlreadyVoided(_) | DocumentHasPayments |
          InvalidTransactionState(_, _) | InsufficientStock(_, _, _) |
          StockAlreadyConsumed(_, _, _) | OverAllocation(_, _, _) | ReconciliationClosed |
          ReconciliationUnbalanced(_) =>
        ApiError.Conflict(ledgerError.toString)
      case TooFewLines | AmountTooLarge | Unbalanced(_, _) | UnknownAccount(_) | InactiveAccount(
            _
          ) | CurrencyMismatch(_, _, _) | MissingExchangeRate(_, _) | UnknownParent(_) |
          ParentTypeMismatch(_, _) | InvalidPeriod(_, _) | UnknownContact(_) | InactiveContact(_) |
          ContactKindMismatch(_, _) | UnknownTaxRate(_) | InactiveTaxRate(_) | UnknownItem(_) |
          InactiveItem(_) | NotAnInventoryItem(_) | WrongAccountType(_, _) | NoLines | ZeroTotal |
          LineAccountRequired(_) | LinePriceRequired(_) | DueBeforeIssue(_, _) |
          VoidBeforeIssue(_, _) | AllocationMismatch(_, _) | InvalidRule(_) | InvalidDraft(_) |
          LineNotOnAccount(_, _) =>
        ApiError.Invalid(ledgerError.toString)
    }
  }

}
