package moneystack.http.request.accounting

import moneystack.model.accounting.*
import moneystack.model.money.PriceMinor
import moneystack.model.Title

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

  def newItem: NewItem = NewItem(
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
