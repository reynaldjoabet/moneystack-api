package moneystack.model.budget

import java.time.Instant

/**
  * One CSV import into an account.
  *
  * @param remaining
  *   how many of the transactions it added are still there to undo
  */
final case class ImportRecord(
    id: ImportId,
    budgetAccountId: BudgetAccountId,
    rows: Int,
    imported: Int,
    duplicates: Int,
    remaining: Int,
    createdAt: Instant
)
