package moneystack.model.budget

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * A spending (or, with `income`, earning) target per period. Periods are `periodLength` units of
  * `recurrence` from `startDate`. Empty filters mean all accounts / all categories of the right
  * kind; a category filter takes its subcategories with it.
  *
  * @param rollover
  *   the previous period's unspent amount is added
  */
final case class Budget(
    id: BudgetId,
    ownerId: Subject,
    name: Title,
    amountMinor: Long,
    currency: CurrencyCode,
    recurrence: Recurrence,
    periodLength: Int,
    startDate: LocalDate,
    endDate: Option[LocalDate],
    budgetAccountIds: List[BudgetAccountId],
    categoryIds: List[CategoryId],
    excludedCategoryIds: List[CategoryId],
    income: Boolean,
    rollover: Boolean,
    categoryLimits: List[CategoryLimit],
    pinned: Boolean,
    archived: Boolean,
    createdAt: Instant
)
