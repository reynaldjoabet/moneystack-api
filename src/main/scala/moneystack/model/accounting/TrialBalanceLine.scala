package moneystack.model.accounting

import moneystack.model.money.AmountMinor
import moneystack.model.Title

final case class TrialBalanceLine(
    accountId: LedgerAccountId,
    code: AccountCode,
    name: Title,
    accountType: AccountType,
    debitMinor: AmountMinor,
    creditMinor: AmountMinor
)
