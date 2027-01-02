package moneystack.model.portfolio

import moneystack.model.money.CurrencyCode

final case class PerformanceReport(
    currency: CurrencyCode,
    returns: Option[Returns],
    curve: List[ReturnPoint]
)
