package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

/**
  * `minAmountMinor` and `maxAmountMinor` are compared in `currency`, or in each account's own when
  * it is absent. Tags on a transaction's splits count as its own.
  *
  * @param search
  *   finds text in the title or note, or an exact amount (`12.50`, `$1,234.56`)
  * @param tags
  *   a transaction needs one of them, if there are any
  * @param excludedTags
  *   a transaction has none of them
  */
final case class TransactionFilter(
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
