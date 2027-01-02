package moneystack.http.response.budget

import java.time.Instant

import moneystack.model.budget.{Action, Rule, RuleCondition, RuleId}
import moneystack.model.Title

/**
  * A [[Rule]] without its owner, who is always the caller.
  */
final case class RuleResponse(
    id: RuleId,
    name: Title,
    position: Int,
    enabled: Boolean,
    matchAll: Boolean,
    conditions: List[RuleCondition],
    actions: List[Action],
    matchCount: Long,
    createdAt: Instant
)

object RuleResponse {

  def from(rule: Rule): RuleResponse = RuleResponse(
    id = rule.id,
    name = rule.name,
    position = rule.position,
    enabled = rule.enabled,
    matchAll = rule.matchAll,
    conditions = rule.conditions,
    actions = rule.actions,
    matchCount = rule.matchCount,
    createdAt = rule.createdAt
  )

}
