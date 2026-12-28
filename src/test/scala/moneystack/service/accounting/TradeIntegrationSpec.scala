package moneystack.service.accounting

import java.time.LocalDate
import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.accounting.*
import moneystack.model.money.{Bps, CurrencyCode, PriceMinor, Quantity}
import moneystack.model.text.{FreeText, Title}
import moneystack.repository.accounting.AccountingColumnCodecs.given
import moneystack.service.accounting.{CatalogService, TradeService}
import moneystack.service.accounting.LedgerService.SystemAccounts
import moneystack.service.accounting.TradeService.{
  NewAllocation,
  NewDocument,
  NewLine,
  NewSettlement
}
import moneystack.testkit.TestServices
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Invoices, bills, settlements and stock over Postgres: postings, numbering, voids, and the checks
  * that refuse.
  */
object TradeIntegrationSpec extends ZIOSpecDefault {

  private def date(month: Int, day: Int) = LocalDate.of(2026, month, day)
  private def quantity(value: String)    = Quantity.assume(BigDecimal(value))
  private def minor(value: Long)         = PriceMinor.assume(value)
  private val farFuture                  = LocalDate.of(2030, 1, 1)
  private val accountant                 = Subject.assume(UUID.randomUUID().toString)

  private val books = ZIO.service[TestServices.Accounting]

  private def contact(kind: ContactKind, name: Title, currency: CurrencyCode = CurrencyCode.USD) =
    books.flatMap(
      _.catalog.createContact(CatalogService.NewContact(kind, name, None, Some(currency)))
    )

  private def stockItem(sku: Sku, sell: Long, cost: Long) =
    books.flatMap(
      _.catalog.createItem(
        CatalogService.NewItem(
          sku,
          Title("Stock item"),
          ItemKind.Inventory,
          Some(minor(sell)),
          Some(minor(cost)),
          None,
          None,
          None
        )
      )
    )

  private def serviceItem(sku: Sku, sell: Long) =
    books.flatMap(
      _.catalog.createItem(
        CatalogService.NewItem(
          sku,
          Title("Service"),
          ItemKind.Service,
          Some(minor(sell)),
          None,
          None,
          None,
          None
        )
      )
    )

  private def itemLine(
      item: Item,
      count: String,
      price: Option[Long] = None,
      tax: Option[TaxRate] = None
  ) =
    NewLine(Some(item.id), None, quantity(count), price.map(minor), None, tax.map(_.id))

  private def createDocument(
      kind: DocumentKind,
      contact: Contact,
      date: LocalDate,
      lines: NewLine*
  ) =
    books.flatMap(
      _.trade.createDocument(
        kind,
        NewDocument(contact.id, date, None, None, None, None, lines.toList),
        accountant
      )
    )

  private def settle(
      kind: DocumentKind,
      contact: Contact,
      date: LocalDate,
      rate: Option[String],
      allocs: (DocumentDetails, Long)*
  ) =
    books.flatMap(
      _.trade.settle(
        kind,
        NewSettlement(
          contact.id,
          date,
          SystemAccounts.Cash.id,
          None,
          None,
          rate.map(r => ExchangeRate.assume(BigDecimal(r))),
          allocs.toList.map((documentDetails, amount) =>
            NewAllocation(documentDetails.document.id, minor(amount))
          )
        ),
        accountant
      )
    )

  private def stockOf(item: Item) =
    books
      .flatMap(_.trade.inventoryValuation(farFuture))
      .map(
        _.rows
          .find(_.itemId == item.id)
          .fold((BigDecimal(0), 0L))(r => (r.quantity, r.valueMinor.value))
      )

  private def status(documentDetails: DocumentDetails) =
    books.flatMap(_.trade.document(documentDetails.document.id)).map(_.map(_.status))

  /**
    * Base-currency balance of the receivable or payable lines tagged with `contact`.
    */
  private def controlBalance(accountId: AccountId, contact: Contact) =
    ZIO.serviceWithZIO[CommonDatabase](database =>
      database.run(
        sql"""SELECT COALESCE(SUM(CASE WHEN side = 'debit' THEN base_amount_minor ELSE -base_amount_minor END), 0)::int8
              FROM accounting.journal_lines WHERE account_id = $accountId AND contact_id = ${contact.id}"""
          .query[Long]
          .run()
          .head
      )
    )

  def spec = suite("accounting trade, over Postgres")(
    test(
      "bills receive stock at cost; invoices issue it at moving average and post cost of goods sold"
    ) {
      for {
        services <- books
        vendor   <- contact(ContactKind.Vendor, Title("Widget Works"))
        customer <- contact(ContactKind.Customer, Title("Acme"))
        widget   <- stockItem(Sku("W-1"), sell = 2_500, cost = 1_000)
        vat      <- services.catalog.createTaxRate(
                 CatalogService.NewTaxRate(TaxCode("VAT20"), Title("VAT 20%"), Bps(2_000))
               )
        bill1 <-
          createDocument(
            DocumentKind.Bill,
            vendor,
            date(1, 10),
            itemLine(widget, "10", tax = Some(vat))
          )
        _ <- createDocument(
               DocumentKind.Bill,
               vendor,
               date(1, 11),
               itemLine(widget, "10", price = Some(1_300))
             )
        invoice <- createDocument(
                     DocumentKind.Invoice,
                     customer,
                     date(1, 20),
                     itemLine(widget, "5", tax = Some(vat))
                   )
        stock <- stockOf(widget)
        short <-
          createDocument(DocumentKind.Invoice, customer, date(1, 21), itemLine(widget, "100")).flip
        next <- createDocument(DocumentKind.Invoice, customer, date(1, 22), itemLine(widget, "1"))
      } yield assertTrue(
        (bill1.document.totalMinor.value: Long) == 12_000L,
        bill1.document.number == "BILL-000001",
        (invoice.document.totalMinor.value: Long) == 15_000L,
        stock == (BigDecimal(15), 23_000L - 5_750L), // 5 of 20 at 23,000
        short == LedgerError.InsufficientStock(Sku("W-1"), BigDecimal(15), BigDecimal(100)),
        next.document.number == "INV-000002" // the refused invoice took no number
      )
    },
    test("invoices issued at the same moment get distinct numbers with no gaps") {
      for {
        buyer   <- contact(ContactKind.Customer, Title("Busy"))
        service <- serviceItem(Sku("S-1"), 1_000)
        docs    <-
          ZIO.foreachPar(1 to 8)(_ =>
            createDocument(DocumentKind.Invoice, buyer, date(1, 5), itemLine(service, "1"))
          )
      } yield assertTrue(
        docs.map(_.document.number).sorted == (1 to 8).map(n => f"INV-$n%06d").toList
      )
    },
    test("receipts settle invoices: partial, over-allocation, voids and status") {
      for {
        services      <- books
        buyer         <- contact(ContactKind.Customer, Title("Beta"))
        service       <- serviceItem(Sku("SETUP-1"), 10_000)
        invoice       <- createDocument(DocumentKind.Invoice, buyer, date(2, 1), itemLine(service, "1"))
        firstPayment  <- settle(DocumentKind.Invoice, buyer, date(2, 5), None, invoice -> 4_000)
        firstStatus   <- status(invoice)
        over          <- settle(DocumentKind.Invoice, buyer, date(2, 6), None, invoice -> 7_000).flip
        secondPayment <- settle(DocumentKind.Invoice, buyer, date(2, 7), None, invoice -> 6_000)
        secondStatus  <- status(invoice)
        paid          <- services.trade.voidDocument(invoice.document.id, date(2, 8), accountant).flip
        _             <- services.trade.voidSettlement(secondPayment.settlement.id, date(2, 9), accountant)
        twice         <-
          services.trade.voidSettlement(secondPayment.settlement.id, date(2, 9), accountant).flip
        thirdStatus <- status(invoice)
        _           <- services.trade.voidSettlement(firstPayment.settlement.id, date(2, 9), accountant)
        voided      <- services.trade.voidDocument(invoice.document.id, date(2, 10), accountant)
        receivable  <- controlBalance(SystemAccounts.Receivables.id, buyer)
      } yield assertTrue(
        firstPayment.settlement.number.startsWith("RCPT-"),
        List(firstStatus, secondStatus, thirdStatus).flatten == List(
          DocumentStatus.PartiallyPaid,
          DocumentStatus.Paid,
          DocumentStatus.PartiallyPaid
        ),
        over == LedgerError.OverAllocation(invoice.document.id, 6_000L, 7_000L),
        paid == LedgerError.DocumentHasPayments,
        twice == LedgerError.AlreadyVoided(date(2, 9)),
        voided.status == DocumentStatus.Void,
        receivable == 0L
      )
    },
    test("refused: two receipts at once that together pay more than is open; one is refused") {
      for {
        buyer   <- contact(ContactKind.Customer, Title("Racer"))
        service <- serviceItem(Sku("RACE-1"), 10_000)
        invoice <- createDocument(DocumentKind.Invoice, buyer, date(2, 1), itemLine(service, "1"))
        results <- ZIO.foreachPar(1 to 2)(_ =>
                     settle(DocumentKind.Invoice, buyer, date(2, 5), None, invoice -> 6_000).either
                   )
        finalStatus <- status(invoice)
      } yield assertTrue(
        results.count(_.isRight) == 1,
        results.collect { case Left(err) => err } == List(
          LedgerError.OverAllocation(invoice.document.id, 4_000L, 6_000L)
        ),
        finalStatus.contains(DocumentStatus.PartiallyPaid)
      )
    },
    test("refused: a receipt for another customer's invoice") {
      for {
        alice   <- contact(ContactKind.Customer, Title("Alice"))
        bob     <- contact(ContactKind.Customer, Title("Bob"))
        service <- serviceItem(Sku("X-1"), 1_000)
        invoice <- createDocument(DocumentKind.Invoice, alice, date(2, 1), itemLine(service, "1"))
        err     <- settle(DocumentKind.Invoice, bob, date(2, 2), None, invoice -> 500).flip
      } yield assertTrue(
        err == LedgerError.AllocationMismatch(invoice.document.id, "not a invoice of this contact")
      )
    },
    test("foreign-currency receipts realise exchange differences and clear the receivable exactly") {
      for {
        services <- books
        buyer    <- contact(ContactKind.Customer, Title("Gamma GmbH"), CurrencyCode.EUR)
        service  <- serviceItem(Sku("AUDIT-1"), 99_999)
        _        <- services.ledger.setRate(
               FxRate(CurrencyCode.EUR, date(3, 1), ExchangeRate.assume(BigDecimal("1.0833")))
             )
        invoice      <- createDocument(DocumentKind.Invoice, buyer, date(3, 2), itemLine(service, "1"))
        firstPayment <-
          settle(DocumentKind.Invoice, buyer, date(3, 10), Some("1.2"), invoice -> 33_333)
        secondPayment <-
          settle(DocumentKind.Invoice, buyer, date(3, 11), Some("0.9777"), invoice -> 33_333)
        last        <- settle(DocumentKind.Invoice, buyer, date(3, 12), Some("1.0833"), invoice -> 33_333)
        receivable  <- controlBalance(SystemAccounts.Receivables.id, buyer)
        finalStatus <- status(invoice)
        aged        <- services.trade.aging(DocumentKind.Invoice, farFuture)
      } yield assertTrue(
        invoice.document.currency == CurrencyCode.EUR,
        (invoice.document.controlBaseMinor.value: Long) == 108_329L, // round(99,999 x 1.0833)
        firstPayment.settlement.fxEntryId.isDefined,
        secondPayment.settlement.fxEntryId.isDefined,
        receivable == 0L,
        finalStatus.contains(DocumentStatus.Paid),
        !aged.documents.exists(_.documentId == invoice.document.id),
        last.allocations.map(_.amountMinor.value: Long) == List(33_333L)
      )
    },
    test("voiding an invoice returns its stock; voiding a bill needs that stock on hand") {
      for {
        services  <- books
        vendor    <- contact(ContactKind.Vendor, Title("Parts Inc"))
        customer  <- contact(ContactKind.Customer, Title("Delta"))
        part      <- stockItem(Sku("P-1"), sell = 900, cost = 500)
        bill      <- createDocument(DocumentKind.Bill, vendor, date(4, 1), itemLine(part, "4"))
        invoice   <- createDocument(DocumentKind.Invoice, customer, date(4, 2), itemLine(part, "3"))
        afterSale <- stockOf(part)
        consumed  <- services.trade.voidDocument(bill.document.id, date(4, 3), accountant).flip
        _         <- services.trade.voidDocument(invoice.document.id, date(4, 3), accountant)
        restored  <- stockOf(part)
        _         <- services.trade.voidDocument(bill.document.id, date(4, 4), accountant)
        emptied   <- stockOf(part)
        again     <- services.trade.voidDocument(bill.document.id, date(4, 5), accountant).flip
      } yield assertTrue(
        consumed == LedgerError.StockAlreadyConsumed(Sku("P-1"), BigDecimal(1), BigDecimal(4)),
        afterSale == (BigDecimal(1), 500L),
        restored == (BigDecimal(4), 2_000L),
        emptied == (BigDecimal(0), 0L),
        again == LedgerError.AlreadyVoided(date(4, 4))
      )
    },
    test("stock adjustments value increases at cost and decreases at average") {
      def adjust(item: Item, quantity: String, value: Option[Long]) =
        books.flatMap(
          _.trade.adjustStock(
            TradeService.NewAdjustment(
              item.id,
              date(5, 1),
              BigDecimal(quantity),
              value.map(minor),
              None,
              FreeText("count")
            ),
            accountant
          )
        )
      for {
        item           <- stockItem(Sku("A-1"), sell = 1_000, cost = 700)
        increased      <- adjust(item, "5", None)
        increasedAgain <- adjust(item, "5", Some(4_000))
        down           <- adjust(item, "-2", None)
        short          <- adjust(item, "-100", None).flip
        service        <- serviceItem(Sku("S-ADJ"), 100)
        notInv         <- adjust(service, "1", Some(1)).flip
        left           <- stockOf(item)
      } yield assertTrue(
        increased.valueMinor == 3_500L,
        increasedAgain.valueMinor == 4_000L,
        down.valueMinor == -1_500L, // 2 of 10 at 7,500
        short == LedgerError.InsufficientStock(Sku("A-1"), BigDecimal(8), BigDecimal(100)),
        notInv == LedgerError.NotAnInventoryItem(Sku("S-ADJ")),
        left == (BigDecimal(8), 6_000L)
      )
    },
    test("refused: a SKU taken, also by requests at the same moment") {
      for {
        results <- ZIO.foreachPar(1 to 6)(_ => serviceItem(Sku("DUP-1"), 100).either)
      } yield assertTrue(
        results.count(_.isRight) == 1,
        results
          .collect { case Left(err) => err }
          .forall(_ == LedgerError.DuplicateCode("item", "DUP-1"))
      )
    }
  ).provideLayer(TestServices.accounting) @@ TestAspect.timeout(3.minutes)

}
