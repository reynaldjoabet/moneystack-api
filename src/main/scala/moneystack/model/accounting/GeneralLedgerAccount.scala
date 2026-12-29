package moneystack.model.accounting

import moneystack.model.money.AmountMinor
import moneystack.model.Title

final case class GeneralLedgerAccount(
    accountId: LedgerAccountId,
    code: AccountCode,
    name: Title,
    openingMinor: AmountMinor,
    lines: List[GeneralLedgerLine],
    closingMinor: AmountMinor
)
