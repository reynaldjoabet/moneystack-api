package moneystack.http.error

import moneystack.model.error.BudgetError
import resourceserver.http.error.ApiError

/**
  * How the budget routes answer an error.
  */
object BudgetApiError {

  /**
    * No `case _`: a new error does not compile until it has an answer. None of them hold anything
    * internal.
    */
  def of(budgetError: BudgetError): ApiError = {
    import BudgetError.*
    budgetError match {
      case BudgetAccountNotFound(_) | CategoryNotFound(_) | PayeeNotFound(_) | TagNotFound(_) |
          TransactionNotFound(_) | BudgetNotFound(_) | RecurringTransactionNotFound(_) |
          RejectedRecurringTransactionNotFound(_) | ObjectiveNotFound(_) | RuleNotFound(_) |
          TransactionTemplateNotFound(_) | ImportNotFound(_) =>
        ApiError.NotFound(budgetError.toString)
      case ReadOnlyBudgetAccount(_) => ApiError.Forbidden(budgetError.toString)
      case RecurringTransactionFinished(_) | AlreadyRecorded(_, _) | RestoreBlocked(_) |
          TransfersBetween(_) | TooManyInvitations | TooManySharedBudgetAccounts =>
        ApiError.Conflict(budgetError.toString)
      case ImportFailed(errors)             => ApiError.BadRequest(errors.mkString("; "))
      case Invalid(_) | MissingFxRate(_, _) => ApiError.BadRequest(budgetError.toString)
    }
  }

}
