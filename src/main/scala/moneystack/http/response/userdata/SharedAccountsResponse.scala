package moneystack.http.response.userdata

import com.github.plokhotnyuk.jsoniter_scala.macros.named
import moneystack.model.budget.SharedBudgetAccount

/**
  * Like every refusal ([[resourceserver.model.error.ErrorResponse]]), and with the accounts that
  * others would lose, so that an app can show them and ask.
  */
final case class SharedAccountsResponse(
    error: String,
    @named("error_description") errorDescription: String,
    sharedAccounts: List[SharedBudgetAccount]
)
