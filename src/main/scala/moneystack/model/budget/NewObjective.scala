package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class NewObjective(
    kind: ObjectiveKind,
    name: Title,
    targetMinor: Long,
    currency: CurrencyCode,
    dueDate: Option[LocalDate],
    counterparty: Option[Title]
)
