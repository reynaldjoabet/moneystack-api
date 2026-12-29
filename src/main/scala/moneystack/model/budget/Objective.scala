package moneystack.model.budget

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

final case class Objective(
    id: ObjectiveId,
    ownerId: Subject,
    kind: ObjectiveKind,
    name: Title,
    targetMinor: Long,
    currency: CurrencyCode,
    dueDate: Option[LocalDate],
    counterparty: Option[Title],
    archived: Boolean,
    createdAt: Instant
)
