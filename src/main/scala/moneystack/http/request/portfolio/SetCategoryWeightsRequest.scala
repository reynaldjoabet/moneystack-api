package moneystack.http.request.portfolio

import moneystack.model.money.Bps
import moneystack.model.Title

final case class SetCategoryWeightsRequest(weights: List[CategoryWeight]) {
  def allocations: List[(Title, Bps)] = weights.map(c => c.category -> c.weightBps)
}
