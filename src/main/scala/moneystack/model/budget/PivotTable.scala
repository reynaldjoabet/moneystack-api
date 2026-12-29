package moneystack.model.budget

import moneystack.model.money.CurrencyCode
import moneystack.model.Period

final case class PivotTable(
    lineDimension: PivotDimension,
    columnDimension: PivotDimension,
    period: Period,
    currency: CurrencyCode,
    columns: List[PivotColumn],
    lines: List[PivotLine],
    totalMinor: Long
)
