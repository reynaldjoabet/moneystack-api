package moneystack.http.request.accounting

import moneystack.model.accounting.*
import moneystack.model.money.PriceMinor
import moneystack.model.Title

/**
  * @param incomeAccountId
  *   None is Sales of the system chart
  * @param expenseAccountId
  *   None is COGS or G&A of the system chart
  * @param inventoryAccountId
  *   None is Inventory of the system chart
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
) {

  def toNewItem: NewItem = NewItem(
    sku = sku,
    name = name,
    kind = kind,
    sellPriceMinor = sellPriceMinor,
    costPriceMinor = costPriceMinor,
    incomeAccountId = incomeAccountId,
    expenseAccountId = expenseAccountId,
    inventoryAccountId = inventoryAccountId
  )

}
