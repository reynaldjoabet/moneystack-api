package moneystack.model.budget

import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * One level of nesting: a subcategory's totals roll up into its parent. An archived category keeps
  * its transactions but takes no new ones. New transactions in the category start with
  * `defaultTags`.
  */
final case class Category(
    id: CategoryId,
    ownerId: Subject,
    name: Title,
    kind: CategoryKind,
    parentId: Option[CategoryId],
    colour: Option[String],
    archived: Boolean,
    defaultTags: List[TagId] = Nil
)
