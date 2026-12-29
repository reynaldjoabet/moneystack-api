package moneystack.model.accounting

import java.time.Instant

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

final case class LedgerAccount(
    id: LedgerAccountId,
    code: AccountCode,
    name: Title,
    accountType: AccountType,
    currency: CurrencyCode,
    parentId: Option[LedgerAccountId],
    active: Boolean,
    createdAt: Instant
)
