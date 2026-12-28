package moneystack.service.accounting

import java.time.temporal.ChronoUnit
import java.time.LocalDate
import java.util.UUID

import zio.*

import moneystack.model.accounting.*
import moneystack.model.accounting.{TradeApi, WorkflowApi}
import moneystack.model.text.FreeText
import moneystack.repository.accounting.{ContactRepository, DocumentRepository, WorkflowRepository}
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import cats.syntax.all.*
import com.augustnagro.magnum.DbCon
import AccountingChecks.*

/**
  * Document drafts, history events and recurring documents.
  */
final class WorkflowService(database: CommonDatabase, trade: TradeService) {

  import WorkflowService.*

  private def checkContact(documentKind: DocumentKind, contactId: ContactId)(using
      DbCon
  ): LedgerResult[Unit] =
    ContactRepository.find(contactId) match {
      case None                                          => Left(LedgerError.UnknownContact(contactId))
      case Some(c) if c.kind != documentKind.contactKind =>
        Left(LedgerError.ContactKindMismatch(contactId, documentKind.contactKind.key))
      case Some(_) => unit
    }

  private def view(draft: Draft): LedgerResult[DraftView] =
    Payload.read(draft.payload).map(DraftView(draft, _))

  def saveDraft(
      documentKind: DocumentKind,
      draftId: Option[DraftId],
      newDocument: TradeApi.NewDocument,
      by: Subject
  ): IO[LedgerError, DraftView] =
    Clock.instant.flatMap { now =>
      database.transactOrRollback {
        for {
          _             <- checkContact(documentKind, newDocument.contactId)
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
                           newDocument.contactId,
                           Payload.write(newDocument),
                           existingDraft.fold(by)(_.createdBy),
                           existingDraft.fold(now)(_.createdAt),
                           now
                         )
                       )
        } yield DraftView(savedDraft, newDocument)
      }
    }

  /**
    * Drafts whose stored request can't be read any more are left out.
    */
  def drafts(documentKind: DocumentKind): UIO[List[DraftView]] =
    database
      .connect(WorkflowRepository.drafts(documentKind))
      .map(_.flatMap(d => view(d).toOption))

  def deleteDraft(draftId: DraftId): IO[LedgerError, Unit] =
    database
      .connect(WorkflowRepository.deleteDraft(draftId))
      .filterOrFail(identity)(LedgerError.DraftNotFound(draftId))
      .unit

  /**
    * Issues the draft and deletes it, together.
    */
  def issueDraft(draftId: DraftId, by: Subject): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap { now =>
      database.transactOrRollback {
        for {
          draft       <- WorkflowRepository.takeDraft(draftId).toRight(LedgerError.DraftNotFound(draftId))
          newDocument <- Payload.read(draft.payload)
          issued      <- trade.createDocumentInTransaction(draft.kind, newDocument, by, now)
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
      database.transactOrRollback {
        for {
          document <-
            DocumentRepository.find(documentId).toRight(LedgerError.DocumentNotFound(documentId))
          _                 <- document.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          addedDocumentEvent = DocumentEvent(documentId, documentEventKind, note, Some(by), now)
          _                  = WorkflowRepository.addEvent(addedDocumentEvent)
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
    database.transactOrRollback(
      DocumentRepository
        .find(documentId)
        .toRight(LedgerError.DocumentNotFound(documentId))
        .map(_ => WorkflowRepository.events(documentId))
    )

  private def recurringView(recurring: Recurring): Option[RecurringView] =
    Payload
      .read(recurring.payload)
      .toOption
      .map(
        RecurringView(
          recurring,
          _,
          Option.when(recurring.active)(recurring.due(recurring.nextIndex)).flatten
        )
      )

  def createRecurring(
      documentKind: DocumentKind,
      newRecurring: NewRecurring,
      by: Subject
  ): IO[LedgerError, RecurringView] =
    Clock.instant.flatMap { now =>
      database.transactOrRollback {
        for {
          _ <- checkContact(documentKind, newRecurring.document.contactId)
          _ <- check(
                 newRecurring.interval.forall(i => i >= 1 && i <= 366),
                 LedgerError.InvalidDraft("interval must be 1-366")
               )
          _ <- check(
                 newRecurring.maxOccurrences.forall(_ > 0),
                 LedgerError.InvalidDraft("max occurrences must be positive")
               )
          _ <- check(
                 newRecurring.endDate.forall(!_.isBefore(newRecurring.document.date)),
                 LedgerError.InvalidDraft("the end date is before the first issue")
               )
          _        <- check(newRecurring.document.lines.nonEmpty, LedgerError.NoLines)
          recurring = WorkflowRepository.createRecurring(
                        Recurring(
                          RecurringId.assume(UUID.randomUUID()),
                          documentKind,
                          newRecurring.document.contactId,
                          Payload.write(newRecurring.document),
                          newRecurring.every,
                          newRecurring.interval.getOrElse(1),
                          newRecurring.document.date,
                          newRecurring.endDate,
                          newRecurring.maxOccurrences,
                          0,
                          active = true,
                          by,
                          now
                        )
                      )
        } yield RecurringView(recurring, newRecurring.document, recurring.due(0))
      }
    }

  def recurring: UIO[List[RecurringView]] =
    database.connect(WorkflowRepository.recurring).map(_.flatMap(recurringView))

  def setRecurringActive(recurringId: RecurringId, active: Boolean): UIO[Option[RecurringView]] =
    database
      .connect(WorkflowRepository.setRecurringActive(recurringId, active))
      .map(_.flatMap(recurringView))

  /**
    * Issues every occurrence due on or before `asOf`, each in a transaction of its own that locks
    * the template, issues the document and moves the template on. A run at the same time waits for
    * the lock and then finds the occurrence done, so none is issued twice. A template stops at its
    * first failure, so no occurrence is skipped.
    */
  def runRecurring(asOf: LocalDate, by: Subject): UIO[RunReport] =
    database.connect(WorkflowRepository.recurring).flatMap { allRecurrings =>
      ZIO.foldLeft(allRecurrings.filter(_.active))(RunReport(Nil, Nil)) { (runReport, r) =>
        Payload.read(r.payload) match {
          case Left(ledgerError) =>
            ZIO.succeed(runReport.copy(failed = runReport.failed :+ (r.id -> ledgerError.toString)))
          case Right(template) =>
            val terms = template.dueDate.map(d => ChronoUnit.DAYS.between(template.date, d))

            /**
              * The next occurrence, issued; `None` when nothing more is due.
              */
            val issueNext: IO[LedgerError, Option[DocumentId]] =
              Clock.instant.flatMap { now =>
                database.transactOrRollback {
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

            def loop(runReportSoFar: RunReport): UIO[RunReport] =
              issueNext.foldZIO(
                err =>
                  ZIO.succeed(
                    runReportSoFar.copy(failed = runReportSoFar.failed :+ (r.id -> err.toString))
                  ),
                {
                  case None     => ZIO.succeed(runReportSoFar)
                  case Some(id) => loop(runReportSoFar.copy(issued = runReportSoFar.issued :+ id))
                }
              )

            loop(runReport)
        }
      }
    }

}

object WorkflowService {

  export WorkflowApi.*
}
