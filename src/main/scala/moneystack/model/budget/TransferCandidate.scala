package moneystack.model.budget

import java.time.LocalDate

/**
  * What the search for transfers needs of an expense or income that can become one side of one.
  */
final case class TransferCandidate(
    id: TransactionId,
    budgetAccountId: BudgetAccountId,
    kind: TransactionKind,
    amountMinor: Long,
    date: LocalDate
) derives CanEqual
