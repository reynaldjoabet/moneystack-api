package moneystack.http.response.userdata

import moneystack.http.response.ResponseEncoder
import moneystack.model.budget.SharedBudgetAccount
import moneystack.model.UserDeletion
import io.github.iltotore.iron.jsoniter.given

given ResponseEncoder[UserDeletion]           = ResponseEncoder.derived[UserDeletion]
given ResponseEncoder[SharedBudgetAccount]    = ResponseEncoder.derived[SharedBudgetAccount]
given ResponseEncoder[SharedAccountsResponse] = ResponseEncoder.derived[SharedAccountsResponse]
