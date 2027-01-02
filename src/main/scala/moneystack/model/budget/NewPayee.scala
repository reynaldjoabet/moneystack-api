package moneystack.model.budget

import moneystack.model.Title

final case class NewPayee(
    name: Title,
    aliases: Option[List[String]],
    defaultCategoryId: Option[CategoryId]
)
