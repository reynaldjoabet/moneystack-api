package moneystack.http.request.budget

import moneystack.model.budget.TransferPair

final case class ReviewTransferPairsRequest(pairs: List[TransferPair])
