package moneystack.model.portfolio

import moneystack.model.money.Bps

final case class GoalFunding(accountId: InvestmentAccountId, shareBps: Bps)
