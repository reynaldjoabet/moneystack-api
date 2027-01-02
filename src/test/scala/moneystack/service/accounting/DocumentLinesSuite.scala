package moneystack.service.accounting

import java.time.Instant
import java.util.UUID

import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.{Bps, PriceMinor, Quantity}
import moneystack.model.Title

class DocumentLinesSuite extends munit.FunSuite {

  private def item(
      sku: String,
      itemKind: ItemKind,
      sell: Option[Long],
      cost: Option[Long],
      active: Boolean = true
  ) =
    Item(
      ItemId.assume(UUID.randomUUID()),
      Sku.assume(sku),
      Title.assume(sku),
      itemKind,
      sell.map(PriceMinor.assume(_)),
      cost.map(PriceMinor.assume(_)),
      SystemAccounts.Sales.id,
      if (itemKind == ItemKind.Inventory) SystemAccounts.CostOfGoodsSold.id
      else SystemAccounts.GeneralExpenses.id,
      Option.when(itemKind == ItemKind.Inventory)(SystemAccounts.Inventory.id),
      active,
      Instant.EPOCH
    )

  private val widget  = item("WIDGET", ItemKind.Inventory, Some(2_500), Some(1_000))
  private val consult = item("CONSULT", ItemKind.Service, Some(15_000), None)
  private val retired = item("OLD", ItemKind.Service, Some(1), None, active = false)
  private val items   = List(widget, consult, retired).map(i => i.id -> i).toMap

  private val vat = TaxRate(
    TaxRateId.assume(UUID.randomUUID()),
    TaxCode("VAT20"),
    Title("VAT"),
    Bps.assume(2_000),
    active = true,
    Instant.EPOCH
  )

  private val rates = Map(vat.id -> vat)

  private def quantity(value: String) = Quantity.assume(BigDecimal(value))

  private def newDocumentLine(
      itemId: Option[ItemId],
      value: String,
      price: Option[Long] = None,
      ledgerAccountId: Option[LedgerAccountId] = None,
      taxRateId: Option[TaxRateId] = None
  ) =
    NewDocumentLine(
      itemId,
      None,
      quantity(value),
      price.map(PriceMinor.assume(_)),
      ledgerAccountId,
      taxRateId
    )

  test("item lines take prices and accounts from the item") {
    val Right(List(sale)) =
      DocumentLines.resolve(
        DocumentKind.Invoice,
        List(newDocumentLine(Some(widget.id), "2", taxRateId = Some(vat.id))),
        items,
        rates
      ): @unchecked
    assertEquals(sale.accountId, SystemAccounts.Sales.id)
    assertEquals(sale.unitPriceMinor.value: Long, 2_500L)
    assertEquals(sale.amountMinor.value: Long, 5_000L)
    assertEquals(sale.taxMinor.value: Long, 1_000L)
    assertEquals(sale.taxBps.map(b => b.value: Int), Some(2_000))

    val Right(List(purchaseDocumentLine)) = DocumentLines.resolve(
      DocumentKind.Bill,
      List(newDocumentLine(Some(widget.id), "4")),
      items,
      rates
    ): @unchecked
    assertEquals(purchaseDocumentLine.accountId, SystemAccounts.Inventory.id)
    assertEquals(purchaseDocumentLine.amountMinor.value: Long, 4_000L)
  }

  test("inventory lines ignore an account override; other item lines honour it") {
    val other                                   = LedgerAccountId.assume(UUID.randomUUID())
    val Right(List(inventoryLine, serviceLine)) = DocumentLines.resolve(
      DocumentKind.Bill,
      List(
        newDocumentLine(Some(widget.id), "1", ledgerAccountId = Some(other)),
        newDocumentLine(Some(consult.id), "1", Some(100), ledgerAccountId = Some(other))
      ),
      items,
      rates
    ): @unchecked
    assertEquals(inventoryLine.accountId, SystemAccounts.Inventory.id)
    assertEquals(serviceLine.accountId, other)
  }

  test("free lines need an account and a price; unknown and inactive references fail") {
    val ledgerAccountId = SystemAccounts.GeneralExpenses.id
    assertEquals(
      DocumentLines
        .resolve(DocumentKind.Bill, List(newDocumentLine(None, "1", Some(100))), items, rates),
      Left(LedgerError.LineAccountRequired(1))
    )
    assertEquals(
      DocumentLines.resolve(
        DocumentKind.Bill,
        List(newDocumentLine(None, "1", ledgerAccountId = Some(ledgerAccountId))),
        items,
        rates
      ),
      Left(LedgerError.LinePriceRequired(1))
    )
    assertEquals(
      DocumentLines
        .resolve(DocumentKind.Bill, List(newDocumentLine(Some(consult.id), "1")), items, rates),
      Left(LedgerError.LinePriceRequired(1))
    ) // no cost price on the service
    assertEquals(
      DocumentLines
        .resolve(DocumentKind.Invoice, List(newDocumentLine(Some(retired.id), "1")), items, rates),
      Left(LedgerError.InactiveItem(retired.sku))
    )
    val ghost = TaxRateId.assume(UUID.randomUUID())
    assertEquals(
      DocumentLines.resolve(
        DocumentKind.Invoice,
        List(newDocumentLine(Some(consult.id), "1", taxRateId = Some(ghost))),
        items,
        rates
      ),
      Left(LedgerError.UnknownTaxRate(ghost))
    )
  }

  test("fractional quantities round the line amount half-even") {
    val Right(List(documentLine)) = DocumentLines.resolve(
      DocumentKind.Invoice,
      List(
        newDocumentLine(
          None,
          "0.333333",
          Some(1_000),
          ledgerAccountId = Some(SystemAccounts.Sales.id)
        )
      ),
      items,
      rates
    ): @unchecked
    assertEquals(documentLine.amountMinor.value: Long, 333L)
  }

}
