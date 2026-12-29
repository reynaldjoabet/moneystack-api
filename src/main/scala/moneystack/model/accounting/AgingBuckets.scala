package moneystack.model.accounting

import moneystack.model.money.AmountMinor

final case class AgingBuckets(
    currentMinor: AmountMinor,
    days1To30Minor: AmountMinor,
    days31To60Minor: AmountMinor,
    days61To90Minor: AmountMinor,
    over90Minor: AmountMinor,
    totalMinor: AmountMinor
)
