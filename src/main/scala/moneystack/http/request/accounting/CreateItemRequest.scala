package moneystack.http.request.accounting

import moneystack.model.accounting.*
import moneystack.model.money.PriceMinor
import moneystack.model.Title

/**
  * Accounts default to Sales / COGS or G&A / Inventory from the system chart.
  */
final case class CreateItemRequest(
    sku: Sku,
    name: Title,
    kind: ItemKind,
    sellPriceMinor: Option[PriceMinor],
    costPriceMinor: Option[PriceMinor],
    incomeAccountId: Option[LedgerAccountId],
    expenseAccountId: Option[LedgerAccountId],
    inventoryAccountId: Option[LedgerAccountId]
)
