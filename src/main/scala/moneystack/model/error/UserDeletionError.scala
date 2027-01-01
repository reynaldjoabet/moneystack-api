package moneystack.model.error

import moneystack.model.budget.SharedBudgetAccount

/**
  * Why the data of a user is not deleted yet.
  */
enum UserDeletionError {

  /**
    * Others would lose these accounts, and the user hasn't said that this is fine.
    */
  case AccountsAreShared(sharedBudgetAccounts: List[SharedBudgetAccount])

}
