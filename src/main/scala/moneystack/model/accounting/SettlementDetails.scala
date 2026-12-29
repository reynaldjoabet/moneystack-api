package moneystack.model.accounting

final case class SettlementDetails(settlement: Settlement, allocations: List[Allocation])
