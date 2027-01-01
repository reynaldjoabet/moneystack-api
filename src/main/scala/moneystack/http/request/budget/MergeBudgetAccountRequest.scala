package moneystack.http.request.budget

import moneystack.model.budget.*

final case class MergeBudgetAccountRequest(
    into: BudgetAccountId,
    deleteTransfersBetween: Option[Boolean]
)
