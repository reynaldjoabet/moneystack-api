package moneystack.http.response.budget

import java.time.{Instant, LocalDate}

import moneystack.model.budget.{
  Budget,
  BudgetAccountId,
  BudgetId,
  CategoryId,
  CategoryLimit,
  Recurrence
}
import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * A [[Budget]] without its owner, who is always the caller.
  */
final case class BudgetResponse(
    id: BudgetId,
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

object BudgetResponse {

  def from(budget: Budget): BudgetResponse = BudgetResponse(
    id = budget.id,
    name = budget.name,
    amountMinor = budget.amountMinor,
    currency = budget.currency,
    recurrence = budget.recurrence,
    periodLength = budget.periodLength,
    startDate = budget.startDate,
    endDate = budget.endDate,
    budgetAccountIds = budget.budgetAccountIds,
    categoryIds = budget.categoryIds,
    excludedCategoryIds = budget.excludedCategoryIds,
    income = budget.income,
    rollover = budget.rollover,
    categoryLimits = budget.categoryLimits,
    pinned = budget.pinned,
    archived = budget.archived,
    createdAt = budget.createdAt
  )

}
