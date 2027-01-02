package moneystack.service.accounting

import java.time.temporal.ChronoUnit
import java.time.LocalDate
import java.util.UUID

import zio.*

import moneystack.http.request.accounting.{
  CreateRecurringDocumentRequest,
  DocumentPayload,
  SaveDocumentRequest
}
import moneystack.http.response.accounting.{DraftResponse, RecurringDocumentResponse}
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.FreeText
import moneystack.repository.accounting.{ContactRepository, DocumentRepository, WorkflowRepository}
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import com.augustnagro.magnum.DbCon
import AccountingChecks.*

/**
  * Document drafts, history events and recurring documents.
  */
final class WorkflowService(database: UserDatabase, trade: TradeService) {

  private def checkContact(documentKind: DocumentKind, contactId: ContactId)(using
      DbCon
  ): LedgerResult[Unit] =
    ContactRepository.find(contactId) match {
      case None                                          => Left(LedgerError.UnknownContact(contactId))
      case Some(c) if c.kind != documentKind.contactKind =>
        Left(LedgerError.ContactKindMismatch(contactId, documentKind.contactKind.key))
      case Some(_) => unit
    }

  private def view(draft: Draft): LedgerResult[DraftResponse] =
    DocumentPayload.read(draft.payload).map(DraftResponse(draft, _))

  def saveDraft(
      documentKind: DocumentKind,
      draftId: Option[DraftId],
      saveDocumentRequest: SaveDocumentRequest,
      by: Subject
  ): IO[LedgerError, DraftResponse] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        for {
          _             <- checkContact(documentKind, saveDocumentRequest.contactId)
          existingDraft <-
            draftId.traverse(i =>
              WorkflowRepository.findDraftForUpdate(i).toRight(LedgerError.DraftNotFound(i))
            )
          _ <- check(
                 existingDraft.forall(_.kind == documentKind),
                 LedgerError.InvalidDraft("a draft can't change between invoice and bill")
               )
          savedDraft = WorkflowRepository.saveDraft(
                         Draft(
                           existingDraft.fold(DraftId.assume(UUID.randomUUID()))(_.id),
                           documentKind,
                           saveDocumentRequest.contactId,
                           DocumentPayload.write(saveDocumentRequest),
                           existingDraft.fold(by)(_.createdBy),
                           existingDraft.fold(now)(_.createdAt),
                           now
                         )
                       )
        } yield DraftResponse(savedDraft, saveDocumentRequest)
      }
    }

  /**
    * Drafts whose stored request can't be read any more are left out.
    */
  def drafts(documentKind: DocumentKind): UIO[List[DraftResponse]] =
    database
      .connectWithoutUser(WorkflowRepository.drafts(documentKind))
      .map(_.flatMap(d => view(d).toOption))

  def deleteDraft(draftId: DraftId): IO[LedgerError, Unit] =
    database
      .connectWithoutUser(WorkflowRepository.deleteDraft(draftId))
      .filterOrFail(identity)(LedgerError.DraftNotFound(draftId))
      .unit

  /**
    * Issues the draft and deletes it, together.
    */
  def issueDraft(draftId: DraftId, by: Subject): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        for {
          draft               <- WorkflowRepository.takeDraft(draftId).toRight(LedgerError.DraftNotFound(draftId))
          saveDocumentRequest <- DocumentPayload.read(draft.payload)
          issued              <- trade.createDocumentInTransaction(draft.kind, saveDocumentRequest, by, now)
        } yield issued
      }
    }

  private def event(
      documentId: DocumentId,
      documentEventKind: DocumentEventKind,
      note: Option[FreeText],
      by: Subject
  ): IO[LedgerError, DocumentEvent] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        for {
          document <-
            DocumentRepository.find(documentId).toRight(LedgerError.DocumentNotFound(documentId))
          _                 <- document.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          addedDocumentEvent = WorkflowRepository.addEvent(
                                 DocumentEvent(documentId, documentEventKind, note, Some(by), now)
                               )
        } yield addedDocumentEvent
      }
    }

  def markSent(
      documentId: DocumentId,
      note: Option[FreeText],
      by: Subject
  ): IO[LedgerError, DocumentEvent] =
    event(documentId, DocumentEventKind.Sent, note, by)

  def remind(
      documentId: DocumentId,
      note: Option[FreeText],
      by: Subject
  ): IO[LedgerError, DocumentEvent] =
    event(documentId, DocumentEventKind.Reminder, note, by)

  def history(documentId: DocumentId): IO[LedgerError, List[DocumentEvent]] =
    database.transactOrRollbackWithoutUser(
      DocumentRepository
        .find(documentId)
        .toRight(LedgerError.DocumentNotFound(documentId))
        .map(_ => WorkflowRepository.events(documentId))
    )

  private def recurringDocumentResponse(
      recurringDocument: RecurringDocument
  ): Option[RecurringDocumentResponse] =
    DocumentPayload
      .read(recurringDocument.payload)
      .toOption
      .map(
        RecurringDocumentResponse(
          recurringDocument,
          _,
          Option
            .when(recurringDocument.active)(recurringDocument.due(recurringDocument.nextIndex))
            .flatten
        )
      )

  def createRecurringDocument(
      documentKind: DocumentKind,
      createRecurringDocumentRequest: CreateRecurringDocumentRequest,
      by: Subject
  ): IO[LedgerError, RecurringDocumentResponse] =
    Clock.instant.flatMap { now =>
      database.transactOrRollbackWithoutUser {
        for {
          _ <- checkContact(documentKind, createRecurringDocumentRequest.document.contactId)
          _ <- check(
                 createRecurringDocumentRequest.interval.forall(i => i >= 1 && i <= 366),
                 LedgerError.InvalidDraft("interval must be 1-366")
               )
          _ <- check(
                 createRecurringDocumentRequest.maxOccurrences.forall(_ > 0),
                 LedgerError.InvalidDraft("max occurrences must be positive")
               )
          _ <- check(
                 createRecurringDocumentRequest.endDate.forall(
                   !_.isBefore(createRecurringDocumentRequest.document.date)
                 ),
                 LedgerError.InvalidDraft("the end date is before the first issue")
               )
          _                <- check(createRecurringDocumentRequest.document.lines.nonEmpty, LedgerError.NoLines)
          recurringDocument = WorkflowRepository.createRecurringDocument(
                                RecurringDocument(
                                  RecurringDocumentId.assume(UUID.randomUUID()),
                                  documentKind,
                                  createRecurringDocumentRequest.document.contactId,
                                  DocumentPayload.write(createRecurringDocumentRequest.document),
                                  createRecurringDocumentRequest.every,
                                  createRecurringDocumentRequest.interval.getOrElse(1),
                                  createRecurringDocumentRequest.document.date,
                                  createRecurringDocumentRequest.endDate,
                                  createRecurringDocumentRequest.maxOccurrences,
                                  0,
                                  active = true,
                                  by,
                                  now
                                )
                              )
        } yield RecurringDocumentResponse(
          recurringDocument,
          createRecurringDocumentRequest.document,
          recurringDocument.due(0)
        )
      }
    }

  def recurringDocuments: UIO[List[RecurringDocumentResponse]] =
    database
      .connectWithoutUser(WorkflowRepository.recurringDocuments)
      .map(_.flatMap(recurringDocumentResponse))

  def setRecurringDocumentActive(
      recurringDocumentId: RecurringDocumentId,
      active: Boolean
  ): UIO[Option[RecurringDocumentResponse]] =
    database
      .connectWithoutUser(
        WorkflowRepository.setRecurringDocumentActive(recurringDocumentId, active)
      )
      .map(_.flatMap(recurringDocumentResponse))

  /**
    * Issues every occurrence due on or before `asOf`, each in a transaction of its own that locks
    * the template, issues the document and moves the template on. A run at the same time waits for
    * the lock and then finds the occurrence done, so none is issued twice. A template stops at its
    * first failure, so no occurrence is skipped.
    */
  def runRecurringDocuments(asOf: LocalDate, by: Subject): UIO[RecurringDocumentRunReport] =
    database.connectWithoutUser(WorkflowRepository.recurringDocuments).flatMap {
      allRecurringDocuments =>
        ZIO.foldLeft(allRecurringDocuments.filter(_.active))(
          RecurringDocumentRunReport(Nil, Nil)
        ) { (recurringDocumentRunReport, r) =>
          DocumentPayload.read(r.payload) match {
            case Left(ledgerError) =>
              ZIO.succeed(
                recurringDocumentRunReport.copy(failed =
                  recurringDocumentRunReport.failed :+ (r.id -> ledgerError.toString)
                )
              )
            case Right(template) =>
              val terms = template.dueDate.map(d => ChronoUnit.DAYS.between(template.date, d))

              /**
                * The next occurrence, issued; `None` when nothing more is due.
                */
              val issueNext: IO[LedgerError, Option[DocumentId]] =
                Clock.instant.flatMap { now =>
                  database.transactOrRollbackWithoutUser {
                    WorkflowRepository
                      .nextIndexForUpdate(r.id)
                      .flatMap(n => r.due(n).filter(!_.isAfter(asOf)).map(n -> _)) match {
                      case None            => Right(None)
                      case Some((n, date)) =>
                        trade
                          .createDocumentInTransaction(
                            r.kind,
                            template.copy(date = date, dueDate = terms.map(date.plusDays)),
                            by,
                            now
                          )
                          .map { documentDetails =>
                            WorkflowRepository.recordRun(r.id, n, documentDetails.document.id)
                            Some(documentDetails.document.id)
                          }
                    }
                  }
                }

              def loop(
                  recurringDocumentRunReportSoFar: RecurringDocumentRunReport
              ): UIO[RecurringDocumentRunReport] =
                issueNext.foldZIO(
                  err =>
                    ZIO.succeed(
                      recurringDocumentRunReportSoFar.copy(failed =
                        recurringDocumentRunReportSoFar.failed :+ (r.id -> err.toString)
                      )
                    ),
                  {
                    case None     => ZIO.succeed(recurringDocumentRunReportSoFar)
                    case Some(id) =>
                      loop(
                        recurringDocumentRunReportSoFar
                          .copy(issued = recurringDocumentRunReportSoFar.issued :+ id)
                      )
                  }
                )

              loop(recurringDocumentRunReport)
          }
        }
    }

}
