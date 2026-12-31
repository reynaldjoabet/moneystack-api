package moneystack.http.error

import moneystack.model.budget.BankProvider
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
      case NotSetUp                              => ApiError.Conflict("Bank connections are not set up")
      case TokensRefused(BankProvider.SimpleFin) =>
        ApiError.BadRequest(
          "SimpleFIN refused the token. Each one works once. If you have not used this one, " +
            "somebody else may have: disable it at SimpleFIN"
        )
      case TokensRefused(_)       => ApiError.BadRequest("The provider refused the token")
      case TooManyRequests        => ApiError.Conflict("The provider wants you to wait a few minutes")
      case ProviderUnavailable    => ApiError.Conflict("The provider did not answer. Try again later")
      case TooManyBankConnections => ApiError.Conflict("At most 10 bank connections")
      case OtherCurrency          => ApiError.BadRequest("The two accounts have different currencies")
      case SyncedJustNow          =>
        ApiError.Conflict("It was synchronized in the last hour, or it needs new tokens")
    }
  }

}
