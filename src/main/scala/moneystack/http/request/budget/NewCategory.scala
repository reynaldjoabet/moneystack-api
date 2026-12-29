package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.Title

final case class NewCategory(
    name: Title,
    kind: CategoryKind,
    parentId: Option[CategoryId],
    colour: Option[String],
    defaultTags: Option[List[TagId]] = None
)
