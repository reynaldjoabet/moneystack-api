package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.Title

final case class CreatePayeeRequest(
    name: Title,
    aliases: Option[List[String]],
    defaultCategoryId: Option[CategoryId]
)
