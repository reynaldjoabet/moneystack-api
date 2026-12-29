package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode

/**
  * `search` finds text in the title or note, or an exact amount (`12.50`, `$1,234.56`).
  * `minAmountMinor` and `maxAmountMinor` are compared in `currency`, or in each account's own when
  * it is absent. A transaction needs one of `tags`, if there are any, and none of `excludedTags`;
  * tags on its splits count.
  */
final case class Filter(
    budgetAccount: Option[BudgetAccountId],
    category: Option[CategoryId],
    search: Option[String],
    from: LocalDate,
    to: LocalDate,
    limit: Int,
    tags: List[TagId] = Nil,
    excludedTags: List[TagId] = Nil,
    minAmountMinor: Option[Long] = None,
    maxAmountMinor: Option[Long] = None,
    currency: Option[CurrencyCode] = None
)
