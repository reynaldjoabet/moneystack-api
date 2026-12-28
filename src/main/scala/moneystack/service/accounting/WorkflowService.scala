package moneystack.service.accounting

import java.time.temporal.ChronoUnit
import java.time.LocalDate
import java.util.UUID

import zio.*

import moneystack.model.accounting.*
import moneystack.model.accounting.{TradeApi, WorkflowApi}
import moneystack.model.text.FreeText
import moneystack.repository.accounting.{ContactRepository, DocumentRepository, OfficeRepository}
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

  private def checkContact(kind: DocumentKind, id: ContactId)(using DbCon): R[Unit] =
    ContactRepository.find(id) match {
      case None                                  => Left(LedgerError.UnknownContact(id))
      case Some(c) if c.kind != kind.contactKind =>
        Left(LedgerError.ContactKindMismatch(id, kind.contactKind.key))
      case Some(_) => unit
    }

  private def view(draft: Draft): R[DraftView] =
    Payload.read(draft.payload).map(DraftView(draft, _))

  def saveDraft(
      kind: DocumentKind,
      id: Option[DraftId],
      request: TradeApi.NewDocument,
      by: Subject
  ): IO[LedgerError, DraftView] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          _        <- checkContact(kind, request.contactId)
          existing <- id.traverse(i =>
                        OfficeRepository.findDraftForUpdate(i).toRight(LedgerError.DraftNotFound(i))
                      )
          _ <- check(
                 existing.forall(_.kind == kind),
                 LedgerError.InvalidDraft("a draft can't change between invoice and bill")
               )
          saved = OfficeRepository.saveDraft(
                    Draft(
                      existing.fold(DraftId.assume(UUID.randomUUID()))(_.id),
                      kind,
                      request.contactId,
                      Payload.write(request),
                      existing.fold(by)(_.createdBy),
                      existing.fold(now)(_.createdAt),
                      now
                    )
                  )
        } yield DraftView(saved, request)
      }
    }

  /**
    * Drafts whose stored request can't be read any more are left out.
    */
  def drafts(kind: DocumentKind): UIO[List[DraftView]] =
    database.run(OfficeRepository.drafts(kind)).map(_.flatMap(d => view(d).toOption))

  def deleteDraft(id: DraftId): IO[LedgerError, Unit] =
    database
      .run(OfficeRepository.deleteDraft(id))
      .filterOrFail(identity)(LedgerError.DraftNotFound(id))
      .unit

  /**
    * Issues the draft and deletes it, together.
    */
  def issueDraft(id: DraftId, by: Subject): IO[LedgerError, DocumentDetails] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          draft  <- OfficeRepository.takeDraft(id).toRight(LedgerError.DraftNotFound(id))
          body   <- Payload.read(draft.payload)
          issued <- trade.createDocumentIn(draft.kind, body, by, now)
        } yield issued
      }
    }

  private def event(
      documentId: DocumentId,
      kind: DocumentEventKind,
      note: Option[FreeText],
      by: Subject
  ): IO[LedgerError, DocumentEvent] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          document <-
            DocumentRepository.find(documentId).toRight(LedgerError.DocumentNotFound(documentId))
          _    <- document.voidedOn.fold(unit)(on => Left(LedgerError.AlreadyVoided(on)))
          added = DocumentEvent(documentId, kind, note, Some(by), now)
          _     = OfficeRepository.addEvent(added)
        } yield added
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
    database.runOrRollback(
      DocumentRepository
        .find(documentId)
        .toRight(LedgerError.DocumentNotFound(documentId))
        .map(_ => OfficeRepository.events(documentId))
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
      kind: DocumentKind,
      request: NewRecurring,
      by: Subject
  ): IO[LedgerError, RecurringView] =
    Clock.instant.flatMap { now =>
      database.runOrRollback {
        for {
          _ <- checkContact(kind, request.document.contactId)
          _ <- check(
                 request.interval.forall(i => i >= 1 && i <= 366),
                 LedgerError.InvalidDraft("interval must be 1-366")
               )
          _ <- check(
                 request.maxOccurrences.forall(_ > 0),
                 LedgerError.InvalidDraft("max occurrences must be positive")
               )
          _ <- check(
                 request.endDate.forall(!_.isBefore(request.document.date)),
                 LedgerError.InvalidDraft("the end date is before the first issue")
               )
          _        <- check(request.document.lines.nonEmpty, LedgerError.NoLines)
          recurring = OfficeRepository.createRecurring(
                        Recurring(
                          RecurringId.assume(UUID.randomUUID()),
                          kind,
                          request.document.contactId,
                          Payload.write(request.document),
                          request.every,
                          request.interval.getOrElse(1),
                          request.document.date,
                          request.endDate,
                          request.maxOccurrences,
                          0,
                          active = true,
                          by,
                          now
                        )
                      )
        } yield RecurringView(recurring, request.document, recurring.due(0))
      }
    }

  def recurring: UIO[List[RecurringView]] =
    database.run(OfficeRepository.recurring).map(_.flatMap(recurringView))

  def setRecurringActive(id: RecurringId, active: Boolean): UIO[Option[RecurringView]] =
    database.run(OfficeRepository.setRecurringActive(id, active)).map(_.flatMap(recurringView))

  /**
    * Issues every occurrence due on or before `asOf`, each in a transaction of its own that locks
    * the template, issues the document and moves the template on. A run at the same time waits for
    * the lock and then finds the occurrence done, so none is issued twice. A template stops at its
    * first failure, so no occurrence is skipped.
    */
  def runRecurring(asOf: LocalDate, by: Subject): UIO[RunReport] =
    database.run(OfficeRepository.recurring).flatMap { all =>
      ZIO.foldLeft(all.filter(_.active))(RunReport(Nil, Nil)) { (report, r) =>
        Payload.read(r.payload) match {
          case Left(err) =>
            ZIO.succeed(report.copy(failed = report.failed :+ (r.id -> err.toString)))
          case Right(template) =>
            val terms = template.dueDate.map(d => ChronoUnit.DAYS.between(template.date, d))

            /**
              * The next occurrence, issued; `None` when nothing more is due.
              */
            val issueNext: IO[LedgerError, Option[DocumentId]] =
              Clock.instant.flatMap { now =>
                database.runOrRollback {
                  OfficeRepository
                    .nextIndexForUpdate(r.id)
                    .flatMap(n => r.due(n).filter(!_.isAfter(asOf)).map(n -> _)) match {
                    case None            => Right(None)
                    case Some((n, date)) =>
                      trade
                        .createDocumentIn(
                          r.kind,
                          template.copy(date = date, dueDate = terms.map(date.plusDays)),
                          by,
                          now
                        )
                        .map { documentDetails =>
                          OfficeRepository.recordRun(r.id, n, documentDetails.document.id)
                          Some(documentDetails.document.id)
                        }
                  }
                }
              }

            def loop(report: RunReport): UIO[RunReport] =
              issueNext.foldZIO(
                err => ZIO.succeed(report.copy(failed = report.failed :+ (r.id -> err.toString))),
                {
                  case None     => ZIO.succeed(report)
                  case Some(id) => loop(report.copy(issued = report.issued :+ id))
                }
              )

            loop(report)
        }
      }
    }

}

object WorkflowService {

  export WorkflowApi.*
}
