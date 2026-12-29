package moneystack.model.budget

import java.time.Instant

import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * Rules run in `position` order; with `matchAll` every condition must hold, otherwise any.
  */
final case class Rule(
    id: RuleId,
    ownerId: Subject,
    name: Title,
    position: Int,
    enabled: Boolean,
    matchAll: Boolean,
    conditions: List[RuleCondition],
    actions: List[Action],
    matchCount: Long,
    createdAt: Instant
)
