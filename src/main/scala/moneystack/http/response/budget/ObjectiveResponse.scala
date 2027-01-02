package moneystack.http.response.budget

import java.time.{Instant, LocalDate}

import moneystack.model.budget.{Objective, ObjectiveId, ObjectiveKind}
import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * An [[Objective]] without its owner, who is always the caller.
  */
final case class ObjectiveResponse(
    id: ObjectiveId,
    kind: ObjectiveKind,
    name: Title,
    targetMinor: Long,
    currency: CurrencyCode,
    dueDate: Option[LocalDate],
    counterparty: Option[Title],
    archived: Boolean,
    createdAt: Instant
)

object ObjectiveResponse {

  def from(objective: Objective): ObjectiveResponse = ObjectiveResponse(
    id = objective.id,
    kind = objective.kind,
    name = objective.name,
    targetMinor = objective.targetMinor,
    currency = objective.currency,
    dueDate = objective.dueDate,
    counterparty = objective.counterparty,
    archived = objective.archived,
    createdAt = objective.createdAt
  )

}
