package moneystack.model.error

import moneystack.model.portfolio.*

final case class ProviderFailed(priceProvider: PriceProvider) derives CanEqual
