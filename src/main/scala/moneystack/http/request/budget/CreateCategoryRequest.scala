package moneystack.http.request.budget

import moneystack.model.budget.*
import moneystack.model.Title

final case class CreateCategoryRequest(
    name: Title,
    kind: CategoryKind,
    parentId: Option[CategoryId],
    colour: Option[String],
    defaultTags: Option[List[TagId]] = None
) {

  def toNewCategory: NewCategory = NewCategory(
    name = name,
    kind = kind,
    parentId = parentId,
    colour = colour,
    defaultTags = defaultTags
  )

}
