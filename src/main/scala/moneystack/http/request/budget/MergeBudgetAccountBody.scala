package moneystack.http.request.budget

import moneystack.model.budget.*

final case class MergeBudgetAccountBody(
    into: BudgetAccountId,
    deleteTransfersBetween: Option[Boolean]
)
