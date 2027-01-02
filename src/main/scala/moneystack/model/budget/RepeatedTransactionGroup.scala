package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.Title

/**
  * Past transactions of one account that may be a recurring one: with the same payee, or without
  * one the same title, and for about the same amount. The title, category and amount are those of
  * the last one. The gaps are the fewest and the most days from one to the next, without the few
  * that are out of step, as after a payment that was missed.
  *
  * @param transactionIds
  *   the newest ones first, and one for each day
  */
final case class RepeatedTransactionGroup(
    budgetAccountId: BudgetAccountId,
    txKind: TransactionKind,
    payeeId: Option[PayeeId],
    title: Title,
    categoryId: Option[CategoryId],
    amountMinor: Long,
    lastDate: LocalDate,
    count: Int,
    shortestGap: Int,
    longestGap: Int,
    transactionIds: List[TransactionId]
)
