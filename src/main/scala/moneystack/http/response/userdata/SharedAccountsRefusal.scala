package moneystack.http.response.userdata

import zio.json.jsonField

import moneystack.model.budget.SharedBudgetAccount

/**
  * Like every refusal ([[resourceserver.model.error.ErrorResponse]]), and with the accounts that
  * others would lose, so that an app can show them and ask.
  */
final case class SharedAccountsRefusal(
    error: String,
    @jsonField("error_description") errorDescription: String,
    sharedAccounts: List[SharedBudgetAccount]
)
