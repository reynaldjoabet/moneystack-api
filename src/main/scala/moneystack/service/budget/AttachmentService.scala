package moneystack.service.budget

import java.util.UUID

import zio.*
import zio.metrics.{Metric, MetricLabel}
import zio.stream.ZStream

import moneystack.attachments.{AttachmentStorage, StagedUpload}
import moneystack.model.budget.*
import moneystack.model.error.AttachmentError
import moneystack.repository.budget.AttachmentRepository
import moneystack.repository.UserDeletionRepository.Reservation
import resourceserver.infra.LogContext
import resourceserver.model.jose.Subject
import resourceserver.model.ByteLimit

/**
  * The files of transactions. Whoever sees a transaction sees its files; only its owner adds and
  * deletes them.
  *
  * @param attachmentStorage
  *   None when this server has no place for files
  */
final class AttachmentService(
    attachmentRepository: AttachmentRepository,
    attachmentStorage: Option[AttachmentStorage]
) {

  import AttachmentService.*

  /**
    * @param stageContent
    *   spools the file from the client to a temp file, only once it is clear that the user may add
    *   one
    */
  def add(owner: Subject, transactionId: TransactionId, fileName: FileName)(
      stageContent: ZIO[Scope, AttachmentError, StagedUpload]
  ): IO[AttachmentError, Attachment] =
    ZIO.scoped {
      for {
        _ <- attachmentRepository
               .canChange(owner, transactionId)
               .flatMap(check(_, AttachmentError.TransactionNotFound(transactionId)))
        storage   <- storageOrFail
        upload    <- stageContent
        _         <- check(upload.sizeBytes <= MaxBytes.toLong, AttachmentError.TooLarge)
        mediaType <- ZIO
                       .fromOption(AttachmentMediaType.of(upload.magicHeader))
                       .orElseFail(AttachmentError.WrongMediaType)
        now        <- Clock.instant
        id         <- ZIO.succeed(AttachmentId(UUID.randomUUID()))
        attachment <- attachmentRepository
                        .reserve(
                          owner,
                          Attachment(
                            id,
                            transactionId,
                            fileName,
                            mediaType,
                            upload.sizeBytes.toInt,
                            now
                          ),
                          MaxPerTransaction,
                          MaxBytesPerUser
                        )
                        .someOrFail(AttachmentError.TooManyAttachments)
        // It can be there although we got no answer, so its row stays until `removeAbandoned`
        _ <- unlessUnavailable("store", id)(storage.store(id, upload, mediaType.key))
               .tapError(_ => attachmentRepository.markDeleted(owner, id, now))
        stored <- Clock.instant.flatMap(attachmentRepository.markStored(owner, id, _))
        _      <- check(stored, AttachmentError.TransactionNotFound(transactionId))
      } yield attachment
    }

  /**
    * Those of the transactions that `user` can see.
    */
  def list(user: Subject, transactionIds: List[TransactionId]): UIO[List[Attachment]] =
    attachmentRepository.list(user, transactionIds)

  def load(
      user: Subject,
      attachmentId: AttachmentId
  ): IO[AttachmentError, (Attachment, ZStream[Any, Throwable, Byte])] =
    for {
      attachment <- attachmentRepository
                      .find(user, attachmentId)
                      .someOrFail(AttachmentError.AttachmentNotFound(attachmentId))
      storage <- storageOrFail
      content <- unlessUnavailable("load", attachmentId)(storage.load(attachmentId))
    } yield (attachment, content)

  def delete(owner: Subject, attachmentId: AttachmentId): IO[AttachmentError, Unit] =
    for {
      now <- Clock.instant
      _   <- attachmentRepository
             .markDeleted(owner, attachmentId, now)
             .flatMap(check(_, AttachmentError.AttachmentNotFound(attachmentId)))
      // The user is done. When the bucket doesn't answer now, `removeAbandoned` tries again
      _ <- ZIO.foreachDiscard(attachmentStorage)(remove(_, attachmentId))
    } yield ()

  /**
    * Mark one bounded batch while holding the reservation. Storage calls run outside the
    * transaction. Only the identifiers already marked for deletion can be removed.
    */
  def deleteBatch(lease: Reservation): UIO[Unit] =
    for {
      now <- Clock.instant
      ids <- attachmentRepository.markAllDeleted(lease, now, 50)
      _   <- ZIO.foreachDiscard(attachmentStorage)(storage =>
             ZIO.foreachDiscard(ids)(remove(storage, _))
           )
    } yield ()

  /**
    * Deletes the files that nobody needs any more. Several servers may do it at once.
    */
  val removeAbandoned: UIO[Unit] =
    ZIO.foreachDiscard(attachmentStorage)(storage =>
      for {
        now   <- Clock.instant
        found <- attachmentRepository.abandoned(now.minus(AbandonedAfter), PageSize, now)
        _     <- ZIO.foreachDiscard(found)(remove(storage, _))
        // The rest comes in the next round
        _ <- (abandonedDeletedMetric.incrementBy(found.size) *>
               ZIO.logInfo("Files deleted that nobody needs") @@
               LogContext.details("count" -> found.size)).when(found.nonEmpty)
      } yield ()
    )

  /**
    * False when the storage doesn't answer.
    */
  private def remove(storage: AttachmentStorage, attachmentId: AttachmentId): UIO[Boolean] =
    unlessUnavailable("delete", attachmentId)(storage.delete(attachmentId))
      .foldZIO(_ => ZIO.succeed(false), _ => attachmentRepository.remove(attachmentId).as(true))

  private val storageOrFail: IO[AttachmentError, AttachmentStorage] =
    ZIO.fromOption(attachmentStorage).orElseFail(AttachmentError.NotSetUp)

  private def unlessUnavailable[A](action: String, attachmentId: AttachmentId)(
      work: Task[A]
  ): IO[AttachmentError, A] =
    work
      .tapErrorCause(cause =>
        storageErrorMetric(action).increment *>
          ZIO.logErrorCause("The place for files failed", cause) @@
          LogContext.details("action" -> action, "attachmentId" -> attachmentId.value)
      )
      .orElseFail(AttachmentError.StorageUnavailable)

  private def check(ok: Boolean, error: AttachmentError): IO[AttachmentError, Unit] =
    ZIO.fail(error).unless(ok).unit

}

object AttachmentService {

  val MaxBytes: ByteLimit = ByteLimit(10 * 1024 * 1024)

  private val MaxPerTransaction = 10
  private val MaxBytesPerUser   = 1024L * 1024 * 1024

  // An upload that is not done by then broke off: one takes a minute at most
  private val AbandonedAfter = 1.day
  private val PageSize       = 500

  private val abandonedDeletedMetric = Metric.counterInt("attachments_abandoned_deleted_total")

  private def storageErrorMetric(action: String) =
    Metric
      .counterInt("attachments_storage_errors_total")
      .tagged(MetricLabel("action", action))

  /**
    * Also deletes what nobody needs, every hour.
    */
  def layer(
      attachmentStorage: Option[AttachmentStorage]
  ): URLayer[AttachmentRepository, AttachmentService] =
    ZLayer.scoped(
      ZIO.fromFunctionZIO { (attachmentRepository: AttachmentRepository) =>
        val attachmentService = AttachmentService(attachmentRepository, attachmentStorage)
        attachmentService.removeAbandoned
          // Also an interruption from within a round, or the loop would end without a word. When the layer
          // is released this doesn't run, and the loop ends
          .catchAllCause(cause => ZIO.logErrorCause("Unneeded files not deleted", cause))
          .repeat(Schedule.spaced(1.hour).jittered)
          .forkScoped
          .when(attachmentStorage.isDefined)
          .as(attachmentService)
      }
    )

}
