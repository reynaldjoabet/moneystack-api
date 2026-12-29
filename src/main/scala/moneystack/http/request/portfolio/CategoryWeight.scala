package moneystack.http.request.portfolio

import moneystack.model.money.Bps
import moneystack.model.Title

final case class CategoryWeight(category: Title, weightBps: Bps)
