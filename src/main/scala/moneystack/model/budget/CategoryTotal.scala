package moneystack.model.budget

final case class CategoryTotal(
    categoryId: Option[CategoryId],
    name: String,
    amountMinor: Long,
    pct: BigDecimal,
    subcategories: List[CategoryTotal]
) derives CanEqual
