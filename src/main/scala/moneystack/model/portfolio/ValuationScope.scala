package moneystack.model.portfolio

/**
  * What a valuation covers: accounts plus their activities or balance snapshots.
  */
final case class ValuationScope(
    accounts: List[InvestmentAccount],
    activities: Map[InvestmentAccountId, List[Activity]],
    snapshots: Map[InvestmentAccountId, List[BalanceSnapshot]]
) {

  val ids: Set[InvestmentAccountId] = accounts.map(_.id).toSet

  /**
    * A transfer is a flow unless its other side is inside the scope.
    */
  def isExternal(cashFlow: CashFlow): Boolean =
    !(cashFlow.transfer && cashFlow.counterAccount.exists(ids.contains))

}
