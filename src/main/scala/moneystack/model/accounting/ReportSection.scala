package moneystack.model.accounting

import moneystack.model.money.AmountMinor

final case class ReportSection(lines: List[ReportLine], totalMinor: AmountMinor)
