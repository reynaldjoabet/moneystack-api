package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.Title

final case class CreateRuleRequest(
    name: Title,
    position: Option[Int],
    matchAll: Option[Boolean],
    conditions: List[RuleCondition],
    actions: List[Action]
) {

  def toNewRule: NewRule = NewRule(
    name = name,
    position = position,
    matchAll = matchAll,
    conditions = conditions,
    actions = actions
  )

}
