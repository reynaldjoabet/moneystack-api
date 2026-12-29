package moneystack.model.budget

import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * A merchant or counterparty. Titles matching its name or an alias pick it up, and its default
  * category with it.
  */
final case class Payee(
    id: PayeeId,
    ownerId: Subject,
    name: Title,
    aliases: List[String],
    defaultCategoryId: Option[CategoryId]
)
