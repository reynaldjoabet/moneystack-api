package moneystack.http.request.budget

import java.time.LocalDate

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class CreateBudgetRequest(
    name: Title,
    amountMinor: Long,
    currency: CurrencyCode,
    recurrence: Recurrence,
    periodLength: Option[Int],
    startDate: LocalDate,
    endDate: Option[LocalDate],
    budgetAccountIds: Option[List[BudgetAccountId]],
    categoryIds: Option[List[CategoryId]],
    excludedCategoryIds: Option[List[CategoryId]],
    income: Option[Boolean],
    rollover: Option[Boolean],
    categoryLimits: Option[List[CategoryLimit]],
    pinned: Option[Boolean]
) {

  def toNewBudget: NewBudget = NewBudget(
    name = name,
    amountMinor = amountMinor,
    currency = currency,
    recurrence = recurrence,
    periodLength = periodLength,
    startDate = startDate,
    endDate = endDate,
    budgetAccountIds = budgetAccountIds,
    categoryIds = categoryIds,
    excludedCategoryIds = excludedCategoryIds,
    income = income,
    rollover = rollover,
    categoryLimits = categoryLimits,
    pinned = pinned
  )

}
