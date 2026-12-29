package moneystack.http.response.budget

import moneystack.model.budget.*

final case class RuleRun(
    matched: Int,
    changed: Int,
    applied: Boolean,
    transactions: List[Transaction]
)
