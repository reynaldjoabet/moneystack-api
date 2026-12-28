package moneystack.model.accounting

import moneystack.model.money.{Bps, CurrencyCode, PriceMinor}
import moneystack.model.text.{Email, Title}

/**
  * The request and response shapes of contacts, tax rates and items.
  */
object CatalogApi {

  final case class NewContact(
      kind: ContactKind,
      name: Title,
      email: Option[Email],
      currency: Option[CurrencyCode]
  )

  final case class NewTaxRate(code: TaxCode, name: Title, rateBps: Bps)

  /**
    * Accounts default to Sales / COGS or G&A / Inventory from the system chart.
    */
  final case class NewItem(
      sku: Sku,
      name: Title,
      kind: ItemKind,
      sellPriceMinor: Option[PriceMinor],
      costPriceMinor: Option[PriceMinor],
      incomeAccountId: Option[LedgerAccountId],
      expenseAccountId: Option[LedgerAccountId],
      inventoryAccountId: Option[LedgerAccountId]
  )

}
