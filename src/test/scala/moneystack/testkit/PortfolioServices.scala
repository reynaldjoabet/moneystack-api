package moneystack.testkit

import moneystack.service.portfolio.{NetWorthService, PortfolioService, VentureService}

final case class PortfolioServices(
    portfolio: PortfolioService,
    netWorth: NetWorthService,
    ventures: VentureService
)
