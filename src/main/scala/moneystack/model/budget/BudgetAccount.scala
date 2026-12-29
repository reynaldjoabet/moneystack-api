package moneystack.model.budget

import java.time.Instant

import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

/**
  * A place money sits. Amounts are minor units of `currency`; credit cards and loans run negative.
  */
final case class BudgetAccount(
    id: BudgetAccountId,
    ownerId: Subject,
    name: Title,
    kind: BudgetAccountKind,
    currency: CurrencyCode,
    openingBalanceMinor: Long,
    archived: Boolean,
    createdAt: Instant
)
