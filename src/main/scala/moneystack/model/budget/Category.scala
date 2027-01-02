package moneystack.model.budget

import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * One level of nesting: a subcategory's totals roll up into its parent.
  *
  * @param archived
  *   it keeps its transactions but takes no new ones
  * @param defaultTags
  *   what new transactions in the category start with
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
