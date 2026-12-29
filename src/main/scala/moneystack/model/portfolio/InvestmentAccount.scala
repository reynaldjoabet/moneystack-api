package moneystack.model.portfolio

import java.time.Instant

import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

final case class InvestmentAccount(
    id: InvestmentAccountId,
    ownerId: Subject,
    name: Title,
    kind: AccountKind,
    tracking: Tracking,
    currency: CurrencyCode,
    group: Option[Title],
    active: Boolean,
    createdAt: Instant
)
