package moneystack.http.response.budget

import moneystack.model.Period

final case class PeriodSpend(period: Period, spentMinor: Long, amountMinor: Long)
