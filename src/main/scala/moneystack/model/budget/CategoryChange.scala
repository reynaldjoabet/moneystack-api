package moneystack.model.budget

final case class CategoryChange(
    categoryId: Option[CategoryId],
    name: String,
    currentMinor: Long,
    previousMinor: Long,
    changeMinor: Long,
    changePct: Option[BigDecimal]
) derives CanEqual
