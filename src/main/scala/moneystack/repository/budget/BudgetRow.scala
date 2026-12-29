package moneystack.repository.budget

import java.time.{Instant, LocalDate}

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.DbCodec

/**
  * The columns of `budget.budgets`: a budget without its category limits.
  */
private[repository] final case class BudgetRow(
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
    pinned: Boolean,
    archived: Boolean,
    createdAt: Instant
) derives DbCodec {

  def toBudget(categoryLimits: List[CategoryLimit]): Budget =
    Budget(
      id,
      ownerId,
      name,
      amountMinor,
      currency,
      recurrence,
      periodLength,
      startDate,
      endDate,
      budgetAccountIds,
      categoryIds,
      excludedCategoryIds,
      income,
      rollover,
      categoryLimits,
      pinned,
      archived,
      createdAt
    )

}

private[repository] object BudgetRow {

  def of(budget: Budget): BudgetRow =
    BudgetRow(
      budget.id,
      budget.ownerId,
      budget.name,
      budget.amountMinor,
      budget.currency,
      budget.recurrence,
      budget.periodLength,
      budget.startDate,
      budget.endDate,
      budget.budgetAccountIds,
      budget.categoryIds,
      budget.excludedCategoryIds,
      budget.income,
      budget.rollover,
      budget.pinned,
      budget.archived,
      budget.createdAt
    )

}
