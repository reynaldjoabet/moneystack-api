package moneystack.model.budget

import moneystack.model.Period

final case class PeriodSpend(period: Period, spentMinor: Long, amountMinor: Long)
