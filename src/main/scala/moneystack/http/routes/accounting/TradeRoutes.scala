package moneystack.http.routes.accounting

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{QueryReader, SetActiveRequest}
import moneystack.http.request.accounting.{given, *}
import moneystack.http.request.JsonBodyReader
import moneystack.http.response.accounting.given
import moneystack.http.response.JsonResponse
import moneystack.http.response.ResponseEncoder
import moneystack.model.accounting.*
import moneystack.service.accounting.{CatalogService, TradeService}
import resourceserver.model.token.AccessTokenClaims

/**
  * Contacts, tax rates, items and inventory, invoices and bills, receipts and bill payments, and
  * their reports.
  */
final class TradeRoutes(catalog: CatalogService, trade: TradeService) {

  import accountingHandlerSupport.*

  /**
    * `POST .../{id}/active` with `{"active": ...}`: 200 with the row, 404 without one.
    */
  private def setActive[A: ResponseEncoder](
      req: Request
  )(set: Boolean => UIO[Option[A]]): ZIO[AccessTokenClaims, Response, Response] =
    withUser(_ =>
      JsonBodyReader
        .read[SetActiveRequest](req)
        .flatMap(setActiveRequest => set(setActiveRequest.active))
        .map(orNotFound)
    )

  private val catalogue = Routes(
    Method.GET / "accountant" / "contacts" -> handler((req: Request) =>
      withUser(_ =>
        QueryReader
          .optional(req, "kind")(ContactKind.parse)
          .flatMap(k => catalog.contacts(k))
          .map(JsonResponse.ok(_))
      )
    ),
    Method.POST / "accountant" / "contacts" -> handler((req: Request) =>
      withJsonBody[CreateContactRequest, Contact](req, Status.Created)((_, createContactRequest) =>
        catalog.createContact(createContactRequest.toNewContact)
      )
    ),
    Method.POST / "accountant" / "contacts" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) => setActive(req)(catalog.setContactActive(ContactId.assume(id), _))
    ),
    Method.GET / "accountant" / "tax-rates" -> handler((_: Request) =>
      respond(_ => catalog.taxRates)
    ),
    Method.POST / "accountant" / "tax-rates" -> handler((req: Request) =>
      withJsonBody[CreateTaxRateRequest, TaxRate](req, Status.Created)((_, createTaxRateRequest) =>
        catalog.createTaxRate(createTaxRateRequest.toNewTaxRate)
      )
    ),
    Method.POST / "accountant" / "tax-rates" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) => setActive(req)(catalog.setTaxRateActive(TaxRateId.assume(id), _))
    ),
    Method.GET / "accountant" / "items"  -> handler((_: Request) => respond(_ => catalog.items)),
    Method.POST / "accountant" / "items" -> handler((req: Request) =>
      withJsonBody[CreateItemRequest, Item](req, Status.Created)((_, createItemRequest) =>
        catalog.createItem(createItemRequest.toNewItem)
      )
    ),
    Method.POST / "accountant" / "items" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) => setActive(req)(catalog.setItemActive(ItemId.assume(id), _))
    ),
    Method.GET / "accountant" / "inventory" / "adjustments" -> handler((req: Request) =>
      withUser(_ => QueryReader.limit(req).flatMap(trade.adjustments).map(JsonResponse.ok(_)))
    ),
    Method.POST / "accountant" / "inventory" / "adjustments" -> handler((req: Request) =>
      withJsonBody[CreateAdjustmentRequest, InventoryAdjustment](req, Status.Created)(
        (user, createAdjustmentRequest) =>
          trade.adjustStock(createAdjustmentRequest.toNewInventoryAdjustment, user)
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
        } yield JsonResponse.ok(documentSummaries)
      )
    ),
    Method.POST / "accountant" / segment -> handler((req: Request) =>
      withJsonBody[SaveDocumentRequest, DocumentDetails](req, Status.Created)(
        (user, saveDocumentRequest) =>
          trade.createDocument(documentKind, saveDocumentRequest.toSaveDocument, user)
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
        withJsonBody[ReversePostingRequest, DocumentDetails](req)((user, reversePostingRequest) =>
          trade.voidDocument(DocumentId.assume(id), reversePostingRequest.date, user)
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
        } yield JsonResponse.ok(settlements)
      )
    ),
    Method.POST / "accountant" / segment -> handler((req: Request) =>
      withJsonBody[CreateSettlementRequest, SettlementDetails](req, Status.Created)(
        (user, createSettlementRequest) =>
          trade.settle(documentKind, createSettlementRequest.toNewSettlement, user)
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
        withJsonBody[ReversePostingRequest, SettlementDetails](req)((user, reversePostingRequest) =>
          trade.voidSettlement(SettlementId.assume(id), reversePostingRequest.date, user)
        )
    )
  )

  private val reports = Routes(
    Method.GET / "accountant" / "reports" / "ar-aging" -> handler((req: Request) =>
      withUser(_ =>
        QueryReader.asOf(req).flatMap(trade.aging(DocumentKind.Invoice, _)).map(JsonResponse.ok(_))
      )
    ),
    Method.GET / "accountant" / "reports" / "ap-aging" -> handler((req: Request) =>
      withUser(_ =>
        QueryReader.asOf(req).flatMap(trade.aging(DocumentKind.Bill, _)).map(JsonResponse.ok(_))
      )
    ),
    Method.GET / "accountant" / "reports" / "sales-tax" -> handler((req: Request) =>
      withUser(_ => QueryReader.period(req).flatMap((f, t) => toResponse(trade.salesTax(f, t))))
    ),
    Method.GET / "accountant" / "reports" / "inventory-valuation" -> handler((req: Request) =>
      withUser(_ => QueryReader.asOf(req).flatMap(trade.inventoryValuation).map(JsonResponse.ok(_)))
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
