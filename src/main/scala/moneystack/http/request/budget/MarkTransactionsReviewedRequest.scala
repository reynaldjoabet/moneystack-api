package moneystack.http.request.budget

import moneystack.model.budget.*

final case class MarkTransactionsReviewedRequest(ids: List[TransactionId])
