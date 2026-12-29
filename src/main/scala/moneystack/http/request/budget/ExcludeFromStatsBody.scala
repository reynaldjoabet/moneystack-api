package moneystack.http.request.budget

import moneystack.model.budget.*

final case class ExcludeFromStatsBody(ids: List[TransactionId], excluded: Boolean)
