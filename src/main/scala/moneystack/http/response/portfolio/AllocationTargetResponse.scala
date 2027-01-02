package moneystack.http.response.portfolio

import moneystack.model.money.Bps
import moneystack.model.portfolio.{AllocationTarget, Taxonomy}
import moneystack.model.Title

/**
  * An [[AllocationTarget]] without its owner, who is always the caller, and without its id, which
  * is new each time the targets are saved.
  */
final case class AllocationTargetResponse(
    taxonomy: Taxonomy,
    category: Title,
    weightBps: Bps
)

object AllocationTargetResponse {

  def from(allocationTarget: AllocationTarget): AllocationTargetResponse = AllocationTargetResponse(
    taxonomy = allocationTarget.taxonomy,
    category = allocationTarget.category,
    weightBps = allocationTarget.weightBps
  )

}
