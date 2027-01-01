package moneystack.http.request.budget

import moneystack.model.budget.*

final case class SetTransactionStatsExclusionRequest(ids: List[TransactionId], excluded: Boolean)
