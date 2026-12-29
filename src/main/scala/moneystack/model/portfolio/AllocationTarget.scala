package moneystack.model.portfolio

import moneystack.model.money.Bps
import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * Target weight of a category under a taxonomy (`asset_kind` and `currency` are built in).
  */
final case class AllocationTarget(
    id: TargetId,
    ownerId: Subject,
    taxonomy: Taxonomy,
    category: Title,
    weightBps: Bps
)
