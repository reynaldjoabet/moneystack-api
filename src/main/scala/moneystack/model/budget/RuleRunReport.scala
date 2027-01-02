package moneystack.model.budget

final case class RuleRunReport(
    matched: Int,
    changed: Int,
    applied: Boolean,
    transactions: List[Transaction]
)
