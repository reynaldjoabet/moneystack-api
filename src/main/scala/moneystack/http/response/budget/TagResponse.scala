package moneystack.http.response.budget

import moneystack.model.budget.{Tag, TagId}
import moneystack.model.Title

/**
  * A [[Tag]] without its owner, who is always the caller.
  */
final case class TagResponse(
    id: TagId,
    name: Title,
    targetPct: Option[BigDecimal]
)

object TagResponse {

  def from(tag: Tag): TagResponse = TagResponse(
    id = tag.id,
    name = tag.name,
    targetPct = tag.targetPct
  )

}
