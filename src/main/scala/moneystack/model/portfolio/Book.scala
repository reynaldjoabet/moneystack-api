package moneystack.model.portfolio

import moneystack.model.money.CurrencyCode

/**
  * An account's state after replaying its activities.
  */
final case class Book(
    accountId: InvestmentAccountId,
    positions: Map[AssetId, Position],
    cash: Map[CurrencyCode, BigDecimal],
    disposals: Vector[Disposal],
    income: Vector[IncomeEvent],
    flows: Vector[CashFlow]
) {

  // Lazy, and not calculated again: a daily history asks an unchanged book for them on every day

  lazy val openPositions: List[Position] = positions.values.filter(_.quantity > 0).toList

  lazy val openPositionsByCurrency: Map[CurrencyCode, List[Position]] =
    openPositions.groupBy(_.currency)

  /**
    * What the open positions cost, in base currency.
    */
  lazy val openCostBase: BigDecimal = openPositions.map(_.costBase).sum

  /**
    * External contributions to date: deposits less withdrawals, plus external transfers.
    */
  def netContribution: BigDecimal =
    flows.filterNot(f => f.transfer && f.counterAccount.isDefined).map(_.amountBase).sum

}

object Book {

  def empty(investmentAccountId: InvestmentAccountId): Book =
    Book(investmentAccountId, Map.empty, Map.empty, Vector.empty, Vector.empty, Vector.empty)

}
