package moneystack.http.response.budget

import moneystack.model.budget.{Category, CategoryId, CategoryKind, TagId}
import moneystack.model.Title

/**
  * A [[Category]] without its owner, who is always the caller.
  */
final case class CategoryResponse(
    id: CategoryId,
    name: Title,
    kind: CategoryKind,
    parentId: Option[CategoryId],
    colour: Option[String],
    archived: Boolean,
    defaultTags: List[TagId]
)

object CategoryResponse {

  def from(category: Category): CategoryResponse = CategoryResponse(
    id = category.id,
    name = category.name,
    kind = category.kind,
    parentId = category.parentId,
    colour = category.colour,
    archived = category.archived,
    defaultTags = category.defaultTags
  )

}
