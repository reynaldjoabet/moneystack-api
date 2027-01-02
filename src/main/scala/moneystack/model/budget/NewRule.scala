package moneystack.model.budget

import moneystack.model.Title

final case class NewRule(
    name: Title,
    position: Option[Int],
    matchAll: Option[Boolean],
    conditions: List[RuleCondition],
    actions: List[Action]
)
