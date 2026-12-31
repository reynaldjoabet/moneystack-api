package moneystack.http.error

import moneystack.model.error.LedgerError
import resourceserver.http.error.ApiError

/**
  * How the accounting routes answer an error.
  */
object LedgerApiError {

  /**
    * No `case _`: a new error does not compile until it has an answer. None of them hold anything
    * internal.
    */
  def of(ledgerError: LedgerError): ApiError = {
    import LedgerError.*
    ledgerError match {
      case EntryNotFound(_) | DocumentNotFound(_) | SettlementNotFound(_) | BankTransactionNotFound(
            _
          ) | DraftNotFound(_) | RecurringDocumentNotFound(_) | ReconciliationNotFound(_) =>
        ApiError.NotFound(ledgerError.toString)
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
        ApiError.BadRequest(ledgerError.toString)
    }
  }

}
