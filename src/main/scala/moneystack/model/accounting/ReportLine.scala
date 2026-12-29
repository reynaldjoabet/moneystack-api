package moneystack.model.accounting

import moneystack.model.money.AmountMinor
import moneystack.model.Title

final case class ReportLine(
    accountId: LedgerAccountId,
    code: AccountCode,
    name: Title,
    amountMinor: AmountMinor
)
