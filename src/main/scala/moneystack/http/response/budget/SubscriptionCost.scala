package moneystack.http.response.budget

import moneystack.model.money.CurrencyCode

/**
  * `loansMonthlyMinor` is the next payment of each loan, when the caller asked for the loans too.
  * It isn't part of the other amounts.
  */
final case class SubscriptionCost(
    currency: CurrencyCode,
    monthlyMinor: Long,
    yearlyMinor: Long,
    count: Int,
    loansMonthlyMinor: Option[Long] = None
)
