package moneystack.http.request.budget

import moneystack.model.budget.*

final case class ToTransfersBody(
    ids: List[TransactionId],
    budgetAccountId: BudgetAccountId,
    dryRun: Option[Boolean]
)
