package moneystack.model.budget

import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * @param targetPct
  *   the most of income its spending should take, for the tag analysis
  */
final case class Tag(id: TagId, ownerId: Subject, name: Title, targetPct: Option[BigDecimal] = None)

object Tag {

  /**
    * Most tags of a transaction, a split, a category or a rule. An import gives every row the tags
    * of its category, so without a limit a small file could fill the memory of the server.
    */
  val MaxPerItem = 50

  /**
    * `ownTagIds`, and as many of `more` as there is room for.
    */
  def added(ownTagIds: List[TagId], more: List[TagId]): List[TagId] =
    if (more.isEmpty) ownTagIds
    else (ownTagIds ++ more).distinct.take(MaxPerItem.max(ownTagIds.size))

}
