package moneystack.http.response.portfolio

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*

final case class PerformanceReport(
    currency: CurrencyCode,
    returns: Option[Returns],
    curve: List[ReturnPoint]
)
