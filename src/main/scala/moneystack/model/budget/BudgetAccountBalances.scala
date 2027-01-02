package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

/**
  * @param netWorthMinor
  *   the sum of every account (credit cards and loans count as they stand, usually negative)
  */
final case class BudgetAccountBalances(
    asOf: LocalDate,
    currency: CurrencyCode,
    budgetAccounts: List[BudgetAccountBalance],
    netWorthMinor: Long
)
