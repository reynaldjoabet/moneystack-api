package moneystack.model.budget

import moneystack.model.money.CurrencyCode
import moneystack.model.Title

/**
  * An account as a provider describes it.
  */
final case class ProviderAccount(
    id: ProviderAccountId,
    name: Title,
    institution: Option[Title],
    currency: CurrencyCode,
    balanceMinor: Option[Long]
)
