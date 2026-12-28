package moneystack.http.accounting

import java.util.UUID

import zio.*
import zio.http.*
import zio.json.JsonEncoder

import moneystack.http.{JsonBody, QueryReader}
import moneystack.http.ActiveBody
import moneystack.http.RouteSupport.Handled
import moneystack.model.accounting.*
import moneystack.service.accounting.{CatalogService, TradeService}
import resourceserver.model.token.AccessTokenClaims

/**
  * Contacts, tax rates, items and inventory, invoices and bills, receipts and bill payments, and
  * their reports.
  */
final class TradeRoutes(catalog: CatalogService, trade: TradeService) {

  import AccountingJson.given

  private val support = AccountingRoutes.support
  import support.*

  /**
    * `POST .../{id}/active` with `{"active": ...}`: 200 with the row, 404 without one.
    */
  private def setActive[A: JsonEncoder](req: Request)(set: Boolean => UIO[Option[A]]): Handled =
    withUser(_ =>
      JsonBody
        .read[ActiveBody](req)
        .flatMap(body => set(body.active))
        .map(orNotFound)
    )

  private val catalogue = Routes(
    Method.GET / "accountant" / "contacts" -> handler((req: Request) =>
      withUser(_ =>
        QueryReader
          .optional(req, "kind")(ContactKind.parse)
          .flatMap(k => catalog.contacts(k))
          .map(JsonBody.ok(_))
      )
    ),
    Method.POST / "accountant" / "contacts" -> handler((req: Request) =>
      withBody[CatalogService.NewContact, Contact](req, Status.Created)((_, newContact) =>
        catalog.createContact(newContact)
      )
    ),
    Method.POST / "accountant" / "contacts" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) => setActive(req)(catalog.setContactActive(ContactId.assume(id), _))
    ),
    Method.GET / "accountant" / "tax-rates" -> handler((_: Request) =>
      respond(_ => catalog.taxRates)
    ),
    Method.POST / "accountant" / "tax-rates" -> handler((req: Request) =>
      withBody[CatalogService.NewTaxRate, TaxRate](req, Status.Created)((_, newTaxRate) =>
        catalog.createTaxRate(newTaxRate)
      )
    ),
    Method.POST / "accountant" / "tax-rates" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) => setActive(req)(catalog.setTaxRateActive(TaxRateId.assume(id), _))
    ),
    Method.GET / "accountant" / "items"  -> handler((_: Request) => respond(_ => catalog.items)),
    Method.POST / "accountant" / "items" -> handler((req: Request) =>
      withBody[CatalogService.NewItem, Item](req, Status.Created)((_, newItem) =>
        catalog.createItem(newItem)
      )
    ),
    Method.POST / "accountant" / "items" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) => setActive(req)(catalog.setItemActive(ItemId.assume(id), _))
    ),
    Method.GET / "accountant" / "inventory" / "adjustments" -> handler((req: Request) =>
      withUser(_ => QueryReader.limit(req).flatMap(trade.adjustments).map(JsonBody.ok(_)))
    ),
    Method.POST / "accountant" / "inventory" / "adjustments" -> handler((req: Request) =>
      withBody[TradeService.NewAdjustment, InventoryAdjustment](req, Status.Created)(
        (user, newAdjustment) => trade.adjustStock(newAdjustment, user)
      )
    )
  )

  /**
    * `/accountant/invoices` or `/accountant/bills`.
    */
  private def documents(segment: String, documentKind: DocumentKind) = Routes(
    Method.GET / "accountant" / segment -> handler((req: Request) =>
      withUser(_ =>
        for {
          contact <-
            QueryReader.optional(req, "contact")(QueryReader.uuid("contact id", ContactId.assume))
          (from, to)        <- QueryReader.period(req)
          limit             <- QueryReader.limit(req)
          documentSummaries <- trade.documents(documentKind, from, to, contact, limit)
        } yield JsonBody.ok(documentSummaries)
      )
    ),
    Method.POST / "accountant" / segment -> handler((req: Request) =>
      withBody[TradeService.NewDocument, DocumentDetails](req, Status.Created)(
        (user, newDocument) => trade.createDocument(documentKind, newDocument, user)
      )
    ),
    Method.GET / "accountant" / segment / uuid("id") -> handler((id: UUID, _: Request) =>
      withUser(_ =>
        trade
          .document(DocumentId.assume(id))
          .map(d => orNotFound(d.filter(_.document.kind == documentKind)))
      )
    ),
    Method.POST / "accountant" / segment / uuid("id") / "void" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.DateBody, DocumentDetails](req)((user, dateBody) =>
          trade.voidDocument(DocumentId.assume(id), dateBody.date, user)
        )
    )
  )

  /**
    * `/accountant/receipts` or `/accountant/bill-payments`.
    */
  private def settlements(segment: String, documentKind: DocumentKind) = Routes(
    Method.GET / "accountant" / segment -> handler((req: Request) =>
      withUser(_ =>
        for {
          (from, to)  <- QueryReader.period(req)
          limit       <- QueryReader.limit(req)
          settlements <- trade.settlements(documentKind, from, to, limit)
        } yield JsonBody.ok(settlements)
      )
    ),
    Method.POST / "accountant" / segment -> handler((req: Request) =>
      withBody[TradeService.NewSettlement, SettlementDetails](req, Status.Created)(
        (user, newSettlement) => trade.settle(documentKind, newSettlement, user)
      )
    ),
    Method.GET / "accountant" / segment / uuid("id") -> handler((id: UUID, _: Request) =>
      withUser(_ =>
        trade
          .settlement(SettlementId.assume(id))
          .map(s => orNotFound(s.filter(_.settlement.kind == documentKind)))
      )
    ),
    Method.POST / "accountant" / segment / uuid("id") / "void" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.DateBody, SettlementDetails](req)((user, dateBody) =>
          trade.voidSettlement(SettlementId.assume(id), dateBody.date, user)
        )
    )
  )

  private val reports = Routes(
    Method.GET / "accountant" / "reports" / "ar-aging" -> handler((req: Request) =>
      withUser(_ =>
        QueryReader.asOf(req).flatMap(trade.aging(DocumentKind.Invoice, _)).map(JsonBody.ok(_))
      )
    ),
    Method.GET / "accountant" / "reports" / "ap-aging" -> handler((req: Request) =>
      withUser(_ =>
        QueryReader.asOf(req).flatMap(trade.aging(DocumentKind.Bill, _)).map(JsonBody.ok(_))
      )
    ),
    Method.GET / "accountant" / "reports" / "sales-tax" -> handler((req: Request) =>
      withUser(_ => QueryReader.period(req).flatMap((f, t) => responseOf(trade.salesTax(f, t))))
    ),
    Method.GET / "accountant" / "reports" / "inventory-valuation" -> handler((req: Request) =>
      withUser(_ => QueryReader.asOf(req).flatMap(trade.inventoryValuation).map(JsonBody.ok(_)))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    catalogue ++
      documents("invoices", DocumentKind.Invoice) ++ documents("bills", DocumentKind.Bill) ++
      settlements("receipts", DocumentKind.Invoice) ++ settlements(
        "bill-payments",
        DocumentKind.Bill
      ) ++
      reports

}
