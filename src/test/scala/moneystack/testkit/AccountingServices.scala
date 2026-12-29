package moneystack.testkit

import moneystack.service.accounting.*

final case class AccountingServices(
    ledger: LedgerService,
    catalog: CatalogService,
    trade: TradeService,
    banking: BankingService,
    workflow: WorkflowService,
    cash: CashService
)
