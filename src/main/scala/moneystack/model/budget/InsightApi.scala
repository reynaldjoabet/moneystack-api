package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

/**
  * The response shapes of the insight routes that are not domain values.
  */
object InsightApi {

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

}
