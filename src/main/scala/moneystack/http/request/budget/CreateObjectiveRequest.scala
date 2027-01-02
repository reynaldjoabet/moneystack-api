package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class CreateObjectiveRequest(
    kind: ObjectiveKind,
    name: Title,
    targetMinor: Long,
    currency: CurrencyCode,
    dueDate: Option[LocalDate],
    counterparty: Option[Title]
) {

  def toNewObjective: NewObjective = NewObjective(
    kind = kind,
    name = name,
    targetMinor = targetMinor,
    currency = currency,
    dueDate = dueDate,
    counterparty = counterparty
  )

}
