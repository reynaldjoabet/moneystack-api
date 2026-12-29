package moneystack.model.budget

final case class LimitStatus(
    categoryId: CategoryId,
    name: String,
    limitMinor: Option[Long],
    spentMinor: Long
)
