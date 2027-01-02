package moneystack.http.routes.accounting

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.request.{QueryReader, SetActiveRequest}
import moneystack.http.request.accounting.{given, *}
import moneystack.http.request.JsonBodyReader
import moneystack.http.response.accounting.given
import moneystack.http.response.JsonResponse
import moneystack.model.accounting.*
import moneystack.service.accounting.{CashService, WorkflowService}
import resourceserver.model.token.AccessTokenClaims

/**
  * Drafts, document history, recurring documents, direct income and expense, transfers and
  * reconciliation.
  */
final class WorkflowRoutes(workflow: WorkflowService, cash: CashService) {

  import accountingHandlerSupport.*

  /**
    * Drafts, history and recurring templates under `/accountant/invoices` or `/accountant/bills`.
    */
  private def byKind(segment: String, documentKind: DocumentKind) = Routes(
    Method.GET / "accountant" / segment / "drafts" -> handler((_: Request) =>
      respond(_ => workflow.drafts(documentKind))
    ),
    Method.POST / "accountant" / segment / "drafts" -> handler((req: Request) =>
      withJsonBody[SaveDocumentRequest, DraftView](req, Status.Created)(
        (user, saveDocumentRequest) =>
          workflow.saveDraft(documentKind, None, saveDocumentRequest.toSaveDocument, user)
      )
    ),
    Method.PUT / "accountant" / segment / "drafts" / uuid("id") -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[SaveDocumentRequest, DraftView](req)((user, saveDocumentRequest) =>
          workflow.saveDraft(
            documentKind,
            Some(DraftId.assume(id)),
            saveDocumentRequest.toSaveDocument,
            user
          )
        )
    ),
    Method.POST / "accountant" / segment / uuid("id") / "sent" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[CreateDocumentEventRequest, DocumentEvent](req)(
          (user, createDocumentEventRequest) =>
            workflow.markSent(DocumentId.assume(id), createDocumentEventRequest.note, user)
        )
    ),
    Method.POST / "accountant" / segment / uuid("id") / "remind" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[CreateDocumentEventRequest, DocumentEvent](req)(
          (user, createDocumentEventRequest) =>
            workflow.remind(DocumentId.assume(id), createDocumentEventRequest.note, user)
        )
    ),
    Method.GET / "accountant" / segment / uuid("id") / "history" -> handler(
      (id: UUID, _: Request) => respond(_ => workflow.history(DocumentId.assume(id)))
    ),
    Method.POST / "accountant" / segment / "recurring" -> handler((req: Request) =>
      withJsonBody[CreateRecurringDocumentRequest, RecurringDocumentView](
        req,
        Status.Created
      )((user, createRecurringDocumentRequest) =>
        workflow.createRecurringDocument(
          documentKind,
          createRecurringDocumentRequest.toNewRecurringDocument,
          user
        )
      )
    )
  )

  private val drafts = Routes(
    Method.DELETE / "accountant" / "drafts" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(_ => workflow.deleteDraft(DraftId.assume(id)))
    ),
    Method.POST / "accountant" / "drafts" / uuid("id") / "issue" -> handler(
      (id: UUID, _: Request) =>
        withUser(user => toResponse(workflow.issueDraft(DraftId.assume(id), user), Status.Created))
    )
  )

  private val recurringDocuments = Routes(
    Method.GET / "accountant" / "recurring" -> handler((_: Request) =>
      respond(_ => workflow.recurringDocuments)
    ),
    Method.POST / "accountant" / "recurring" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(_ =>
          JsonBodyReader
            .read[SetActiveRequest](
              req
            )
            .flatMap(setActiveRequest =>
              workflow
                .setRecurringDocumentActive(RecurringDocumentId.assume(id), setActiveRequest.active)
            )
            .map(orNotFound)
        )
    ),
    Method.POST / "accountant" / "recurring" / "run" -> handler((req: Request) =>
      withUser(user =>
        for {
          today <- QueryReader.today
          asOf  <- QueryReader.asOf(req)
          _     <- ZIO
                 .fail(QueryReader.badRequest("asOf is more than a year ahead"))
                 .when(asOf.isAfter(today.plusYears(1)))
          recurringDocumentRunReport <- workflow.runRecurringDocuments(asOf, user)
        } yield JsonResponse.ok(recurringDocumentRunReport)
      )
    )
  )

  private val cashMovements = Routes(
    Method.POST / "accountant" / "banking" / "money-in" -> handler((req: Request) =>
      withJsonBody[CreateMovementRequest, JournalEntry](req, Status.Created)(
        (user, createMovementRequest) => cash.moneyIn(createMovementRequest.toNewCashMovement, user)
      )
    ),
    Method.POST / "accountant" / "banking" / "money-out" -> handler((req: Request) =>
      withJsonBody[CreateMovementRequest, JournalEntry](req, Status.Created)(
        (user, createMovementRequest) =>
          cash.moneyOut(createMovementRequest.toNewCashMovement, user)
      )
    ),
    Method.POST / "accountant" / "banking" / "transfers" -> handler((req: Request) =>
      withJsonBody[CreateTransferRequest, JournalEntry](req, Status.Created)(
        (user, createTransferRequest) =>
          cash.transfer(createTransferRequest.toNewCashTransfer, user)
      )
    )
  )

  private def reconciliation(id: UUID) = ReconciliationId.assume(id)

  private val reconciliations = Routes(
    Method.GET / "accountant" / "reconciliations" -> handler((req: Request) =>
      withUser(_ =>
        QueryReader
          .optional(req, "account")(QueryReader.uuid("account id", LedgerAccountId.assume))
          .flatMap {
            case Some(a) => cash.reconciliations(a).map(JsonResponse.ok(_))
            case None    => ZIO.fail(QueryReader.badRequest("account is required"))
          }
      )
    ),
    Method.POST / "accountant" / "reconciliations" -> handler((req: Request) =>
      withJsonBody[CreateReconciliationRequest, ReconciliationView](req, Status.Created)(
        (user, createReconciliationRequest) =>
          cash.startReconciliation(createReconciliationRequest.toNewReconciliation, user)
      )
    ),
    Method.GET / "accountant" / "reconciliations" / uuid("id") -> handler((id: UUID, _: Request) =>
      withUser(_ => toResponse(cash.reconciliation(reconciliation(id))))
    ),
    Method.POST / "accountant" / "reconciliations" / uuid("id") / "lines" -> handler(
      (id: UUID, req: Request) =>
        withJsonBody[SetReconciliationLinesClearedRequest, ReconciliationView](req)(
          (_, setReconciliationLinesClearedRequest) =>
            cash.setCleared(
              reconciliation(id),
              setReconciliationLinesClearedRequest.lines.map(l => l.entryId -> l.lineNo),
              setReconciliationLinesClearedRequest.cleared
            )
        )
    ),
    Method.POST / "accountant" / "reconciliations" / uuid("id") / "close" -> handler(
      (id: UUID, _: Request) =>
        withUser(_ => toResponse(cash.closeReconciliation(reconciliation(id))))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    byKind("invoices", DocumentKind.Invoice) ++ byKind(
      "bills",
      DocumentKind.Bill
    ) ++ drafts ++ recurringDocuments ++ cashMovements ++ reconciliations

}
