package moneystack.model.budget

import java.time.LocalDate

/**
  * Income or spending attributed to one category, in a reporting currency. Splits become one entry
  * each; a refund is negative spending in the refunded category; transfers are not income or
  * spending. The database adds up those that a report doesn't keep apart, see [[EntryGroups]], so
  * one entry can stand for many transactions.
  */
final case class Entry(
    date: LocalDate,
    budgetAccountId: BudgetAccountId,
    kind: CategoryKind,
    categoryId: Option[CategoryId],
    amountMinor: Long,
    excludedBudgets: List[BudgetId],
    tags: List[TagId] = Nil
)
