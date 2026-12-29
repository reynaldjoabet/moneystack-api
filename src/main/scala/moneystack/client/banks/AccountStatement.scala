package moneystack.client.banks

import java.time.Instant

import moneystack.model.budget.{ProviderAccountId, ProviderTransaction}

/**
  * @param until
  *   everything before that is in `transactions`
  */
final case class AccountStatement(
    id: ProviderAccountId,
    transactions: List[ProviderTransaction],
    until: Instant
) derives CanEqual
