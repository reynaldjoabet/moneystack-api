package moneystack.client.banks

import java.time.Instant

import moneystack.model.budget.ProviderAccountId

final case class WantedAccount(id: ProviderAccountId, from: Instant)
