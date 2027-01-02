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

  def openPositions: List[Position] = positions.values.filter(_.quantity > 0).toList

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
