package moneystack.service.budget

import java.util.UUID

import zio.*

import moneystack.attachments.AttachmentStorage
import moneystack.model.budget.*
import moneystack.model.error.AttachmentError
import moneystack.repository.budget.AttachmentRepository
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
    * @param readContent
    *   gets the file from the client, only once it is clear that the user may add one
    */
  def add(owner: Subject, transactionId: TransactionId, fileName: FileName)(
      readContent: IO[AttachmentError, Chunk[Byte]]
  ): IO[AttachmentError, Attachment] =
    for {
      _ <- attachmentRepository
             .canChange(owner, transactionId)
             .flatMap(check(_, AttachmentError.TransactionNotFound(transactionId)))
      storage   <- storageOrFail
      content   <- readContent
      _         <- check(content.size <= MaxBytes, AttachmentError.TooLarge)
      mediaType <- ZIO
                     .fromOption(AttachmentMediaType.of(content.take(16).toArray))
                     .orElseFail(AttachmentError.WrongMediaType)
      now        <- Clock.instant
      id         <- ZIO.succeed(AttachmentId(UUID.randomUUID()))
      attachment <- attachmentRepository
                      .reserve(
                        owner,
                        Attachment(id, transactionId, fileName, mediaType, content.size, now),
                        MaxPerTransaction,
                        MaxBytesPerUser
                      )
                      .someOrFail(AttachmentError.TooManyAttachments)
      // It can be there although we got no answer, so its row stays until `removeAbandoned`
      _ <- unlessUnavailable("store", id)(storage.store(id, content, mediaType.key))
             .tapError(_ => attachmentRepository.markDeleted(owner, id, now))
      stored <- Clock.instant.flatMap(attachmentRepository.markStored(id, _))
      _      <- check(stored, AttachmentError.TransactionNotFound(transactionId))
    } yield attachment

  /**
    * Those of the transactions that `user` can see.
    */
  def list(user: Subject, transactionIds: List[TransactionId]): UIO[List[Attachment]] =
    attachmentRepository.list(user, transactionIds)

  def load(
      user: Subject,
      attachmentId: AttachmentId
  ): IO[AttachmentError, (Attachment, Chunk[Byte])] =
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
    * Deletes the files that nobody needs any more. Several servers may do it at once.
    */
  val removeAbandoned: UIO[Unit] =
    ZIO.foreachDiscard(attachmentStorage)(storage =>
      for {
        now   <- Clock.instant
        found <- attachmentRepository.abandoned(now.minus(AbandonedAfter), PageSize, now)
        _     <- ZIO.foreachDiscard(found)(remove(storage, _))
        // The rest comes in the next round
        _ <- (ZIO.logInfo("Files deleted that nobody needs") @@
               LogContext.details("count" -> found.size)).when(found.nonEmpty)
      } yield ()
    )

  private def remove(storage: AttachmentStorage, attachmentId: AttachmentId): UIO[Unit] =
    unlessUnavailable("delete", attachmentId)(storage.delete(attachmentId))
      .foldZIO(_ => ZIO.unit, _ => attachmentRepository.remove(attachmentId))

  private val storageOrFail: IO[AttachmentError, AttachmentStorage] =
    ZIO.fromOption(attachmentStorage).orElseFail(AttachmentError.NotSetUp)

  private def unlessUnavailable[A](action: String, attachmentId: AttachmentId)(
      work: Task[A]
  ): IO[AttachmentError, A] =
    work
      .tapErrorCause(cause =>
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

  /**
    * Also deletes what nobody needs, every hour.
    */
  def layer(
      attachmentStorage: Option[AttachmentStorage]
  ): URLayer[AttachmentRepository, AttachmentService] =
    ZLayer.scoped(
      for {
        attachmentRepository <- ZIO.service[AttachmentRepository]
        attachmentService     = AttachmentService(attachmentRepository, attachmentStorage)
        _                    <- attachmentService.removeAbandoned
               .catchAllCause(cause => ZIO.logErrorCause("Unneeded files not deleted", cause))
               .repeat(Schedule.spaced(1.hour).jittered)
               .forkScoped
               .when(attachmentStorage.isDefined)
      } yield attachmentService
    )

}
