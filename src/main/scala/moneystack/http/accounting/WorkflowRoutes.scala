package moneystack.http.accounting

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.{JsonBody, QueryReader}
import moneystack.http.ActiveBody
import moneystack.model.accounting.*
import moneystack.service.accounting.{CashService, TradeService, WorkflowService}
import resourceserver.model.token.AccessTokenClaims

/**
  * Drafts, document history, recurring documents, direct income and expense, transfers and
  * reconciliation.
  */
final class WorkflowRoutes(workflow: WorkflowService, cash: CashService) {

  import AccountingJson.given

  private val support = AccountingRoutes.support
  import support.*

  /**
    * Drafts, history and recurring templates under `/accountant/invoices` or `/accountant/bills`.
    */
  private def byKind(segment: String, documentKind: DocumentKind) = Routes(
    Method.GET / "accountant" / segment / "drafts" -> handler((_: Request) =>
      respond(_ => workflow.drafts(documentKind))
    ),
    Method.POST / "accountant" / segment / "drafts" -> handler((req: Request) =>
      withBody[TradeService.NewDocument, WorkflowService.DraftView](req, Status.Created)(
        (user, body) => workflow.saveDraft(documentKind, None, body, user)
      )
    ),
    Method.PUT / "accountant" / segment / "drafts" / uuid("id") -> handler(
      (id: UUID, req: Request) =>
        withBody[TradeService.NewDocument, WorkflowService.DraftView](req)((user, newDocument) =>
          workflow.saveDraft(documentKind, Some(DraftId.assume(id)), newDocument, user)
        )
    ),
    Method.POST / "accountant" / segment / uuid("id") / "sent" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.NoteBody, DocumentEvent](req)((user, noteBody) =>
          workflow.markSent(DocumentId.assume(id), noteBody.note, user)
        )
    ),
    Method.POST / "accountant" / segment / uuid("id") / "remind" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.NoteBody, DocumentEvent](req)((user, noteBody) =>
          workflow.remind(DocumentId.assume(id), noteBody.note, user)
        )
    ),
    Method.GET / "accountant" / segment / uuid("id") / "history" -> handler(
      (id: UUID, _: Request) => respond(_ => workflow.history(DocumentId.assume(id)))
    ),
    Method.POST / "accountant" / segment / "recurring" -> handler((req: Request) =>
      withBody[WorkflowService.NewRecurringDocument, WorkflowService.RecurringDocumentView](
        req,
        Status.Created
      )((user, body) => workflow.createRecurringDocument(documentKind, body, user))
    )
  )

  private val drafts = Routes(
    Method.DELETE / "accountant" / "drafts" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(_ => workflow.deleteDraft(DraftId.assume(id)))
    ),
    Method.POST / "accountant" / "drafts" / uuid("id") / "issue" -> handler(
      (id: UUID, _: Request) =>
        withUser(user => responseOf(workflow.issueDraft(DraftId.assume(id), user), Status.Created))
    )
  )

  private val recurringDocuments = Routes(
    Method.GET / "accountant" / "recurring" -> handler((_: Request) =>
      respond(_ => workflow.recurringDocuments)
    ),
    Method.POST / "accountant" / "recurring" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        withUser(_ =>
          JsonBody
            .read[ActiveBody](
              req
            )
            .flatMap(body =>
              workflow.setRecurringDocumentActive(RecurringDocumentId.assume(id), body.active)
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
          runReport <- workflow.runRecurringDocuments(asOf, user)
        } yield JsonBody.ok(runReport)
      )
    )
  )

  private val cashMovements = Routes(
    Method.POST / "accountant" / "banking" / "money-in" -> handler((req: Request) =>
      withBody[CashService.NewMovement, JournalEntry](req, Status.Created)((user, newMovement) =>
        cash.moneyIn(newMovement, user)
      )
    ),
    Method.POST / "accountant" / "banking" / "money-out" -> handler((req: Request) =>
      withBody[CashService.NewMovement, JournalEntry](req, Status.Created)((user, newMovement) =>
        cash.moneyOut(newMovement, user)
      )
    ),
    Method.POST / "accountant" / "banking" / "transfers" -> handler((req: Request) =>
      withBody[CashService.NewTransfer, JournalEntry](req, Status.Created)((user, newTransfer) =>
        cash.transfer(newTransfer, user)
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
            case Some(a) => cash.reconciliations(a).map(JsonBody.ok(_))
            case None    => ZIO.fail(QueryReader.badRequest("account is required"))
          }
      )
    ),
    Method.POST / "accountant" / "reconciliations" -> handler((req: Request) =>
      withBody[CashService.NewReconciliation, ReconciliationView](req, Status.Created)(
        (user, body) => cash.startReconciliation(body, user)
      )
    ),
    Method.GET / "accountant" / "reconciliations" / uuid("id") -> handler((id: UUID, _: Request) =>
      withUser(_ => responseOf(cash.reconciliation(reconciliation(id))))
    ),
    Method.POST / "accountant" / "reconciliations" / uuid("id") / "lines" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.ClearBody, ReconciliationView](req)((_, clearBody) =>
          cash.setCleared(
            reconciliation(id),
            clearBody.lines.map(l => l.entryId -> l.lineNo),
            clearBody.cleared
          )
        )
    ),
    Method.POST / "accountant" / "reconciliations" / uuid("id") / "close" -> handler(
      (id: UUID, _: Request) =>
        withUser(_ => responseOf(cash.closeReconciliation(reconciliation(id))))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    byKind("invoices", DocumentKind.Invoice) ++ byKind(
      "bills",
      DocumentKind.Bill
    ) ++ drafts ++ recurringDocuments ++ cashMovements ++ reconciliations

}
