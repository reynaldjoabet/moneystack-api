package moneystack.http.accounting

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.{JsonBody, QueryReader}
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
  private def byKind(segment: String, kind: DocumentKind) = Routes(
    Method.GET / "accountant" / segment / "drafts" -> handler((_: Request) =>
      run(_ => workflow.drafts(kind))
    ),
    Method.POST / "accountant" / segment / "drafts" -> handler((req: Request) =>
      withBody[TradeService.NewDocument, WorkflowService.DraftView](req, Status.Created)((u, b) =>
        workflow.saveDraft(kind, None, b, u)
      )
    ),
    Method.PUT / "accountant" / segment / "drafts" / uuid("id") -> handler(
      (id: UUID, req: Request) =>
        withBody[TradeService.NewDocument, WorkflowService.DraftView](req)((u, b) =>
          workflow.saveDraft(kind, Some(DraftId.assume(id)), b, u)
        )
    ),
    Method.POST / "accountant" / segment / uuid("id") / "sent" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.NoteBody, DocumentEvent](req)((u, b) =>
          workflow.markSent(DocumentId.assume(id), b.note, u)
        )
    ),
    Method.POST / "accountant" / segment / uuid("id") / "remind" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.NoteBody, DocumentEvent](req)((u, b) =>
          workflow.remind(DocumentId.assume(id), b.note, u)
        )
    ),
    Method.GET / "accountant" / segment / uuid("id") / "history" -> handler(
      (id: UUID, _: Request) => run(_ => workflow.history(DocumentId.assume(id)))
    ),
    Method.POST / "accountant" / segment / "recurring" -> handler((req: Request) =>
      withBody[WorkflowService.NewRecurring, WorkflowService.RecurringView](req, Status.Created)(
        (u, b) => workflow.createRecurring(kind, b, u)
      )
    )
  )

  private val drafts = Routes(
    Method.DELETE / "accountant" / "drafts" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(_ => workflow.deleteDraft(DraftId.assume(id)))
    ),
    Method.POST / "accountant" / "drafts" / uuid("id") / "issue" -> handler(
      (id: UUID, _: Request) =>
        authed(u => reply(workflow.issueDraft(DraftId.assume(id), u), Status.Created))
    )
  )

  private val recurring = Routes(
    Method.GET / "accountant" / "recurring" -> handler((_: Request) =>
      run(_ => workflow.recurring)
    ),
    Method.POST / "accountant" / "recurring" / uuid("id") / "active" -> handler(
      (id: UUID, req: Request) =>
        authed(_ =>
          JsonBody
            .read[AccountingJson.ActiveBody](
              req
            )
            .flatMap(b => workflow.setRecurringActive(RecurringId.assume(id), b.active))
            .map(orNotFound)
        )
    ),
    Method.POST / "accountant" / "recurring" / "run" -> handler((req: Request) =>
      authed(u =>
        for {
          today <- QueryReader.today
          asOf  <- QueryReader.asOf(req)
          _     <- ZIO
                 .fail(QueryReader.bad("asOf is more than a year ahead"))
                 .when(asOf.isAfter(today.plusYears(1)))
          report <- workflow.runRecurring(asOf, u)
        } yield JsonBody.ok(report)
      )
    )
  )

  private val money = Routes(
    Method.POST / "accountant" / "banking" / "money-in" -> handler((req: Request) =>
      withBody[CashService.NewMovement, JournalEntry](req, Status.Created)((u, b) =>
        cash.moneyIn(b, u)
      )
    ),
    Method.POST / "accountant" / "banking" / "money-out" -> handler((req: Request) =>
      withBody[CashService.NewMovement, JournalEntry](req, Status.Created)((u, b) =>
        cash.moneyOut(b, u)
      )
    ),
    Method.POST / "accountant" / "banking" / "transfers" -> handler((req: Request) =>
      withBody[CashService.NewTransfer, JournalEntry](req, Status.Created)((u, b) =>
        cash.transfer(b, u)
      )
    )
  )

  private def reconciliation(id: UUID) = ReconciliationId.assume(id)

  private val reconciliations = Routes(
    Method.GET / "accountant" / "reconciliations" -> handler((req: Request) =>
      authed(_ =>
        QueryReader
          .optional(req, "account")(QueryReader.uuid("account id", AccountId.assume))
          .flatMap {
            case Some(a) => cash.reconciliations(a).map(JsonBody.ok(_))
            case None    => ZIO.fail(QueryReader.bad("account is required"))
          }
      )
    ),
    Method.POST / "accountant" / "reconciliations" -> handler((req: Request) =>
      withBody[CashService.NewReconciliation, ReconciliationView](req, Status.Created)((u, b) =>
        cash.startReconciliation(b, u)
      )
    ),
    Method.GET / "accountant" / "reconciliations" / uuid("id") -> handler((id: UUID, _: Request) =>
      authed(_ => reply(cash.reconciliation(reconciliation(id))))
    ),
    Method.POST / "accountant" / "reconciliations" / uuid("id") / "lines" -> handler(
      (id: UUID, req: Request) =>
        withBody[AccountingJson.ClearBody, ReconciliationView](req)((_, b) =>
          cash.setCleared(reconciliation(id), b.lines.map(l => l.entryId -> l.lineNo), b.cleared)
        )
    ),
    Method.POST / "accountant" / "reconciliations" / uuid("id") / "close" -> handler(
      (id: UUID, _: Request) => authed(_ => reply(cash.closeReconciliation(reconciliation(id))))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] =
    byKind("invoices", DocumentKind.Invoice) ++ byKind(
      "bills",
      DocumentKind.Bill
    ) ++ drafts ++ recurring ++ money ++ reconciliations

}
