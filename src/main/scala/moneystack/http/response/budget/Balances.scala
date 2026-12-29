package moneystack.http.response.budget

import java.time.LocalDate

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode

/**
  * `netWorthMinor` sums every account (credit cards and loans count as they stand, usually
  * negative).
  */
final case class Balances(
    asOf: LocalDate,
    currency: CurrencyCode,
    budgetAccounts: List[BudgetAccountBalance],
    netWorthMinor: Long
)
