package moneystack.http.error

import moneystack.model.error.BankConnectionError
import resourceserver.http.error.ApiError

/**
  * How the routes for bank connections answer an error.
  */
object BankConnectionApiError {

  /**
    * No `case _`: a new error does not compile until it has an answer.
    */
  def of(bankConnectionError: BankConnectionError): ApiError = {
    import BankConnectionError.*
    bankConnectionError match {
      case BankConnectionNotFound(_) | ConnectedBankAccountNotFound(_) | BudgetAccountNotFound(_) =>
        ApiError.NotFound(bankConnectionError.toString)
      case NotSetUp               => ApiError.Conflict("Bank connections are not set up")
      case NewTokensNeeded        => ApiError.Conflict("It needs new tokens first")
      case TooManyBankConnections => ApiError.Conflict("At most 10 bank connections")
      case OtherCurrency          => ApiError.BadRequest("The two accounts have different currencies")
      case SyncedJustNow          =>
        ApiError.Conflict("It was synchronized in the last hour, or it needs new tokens")
    }
  }

}
