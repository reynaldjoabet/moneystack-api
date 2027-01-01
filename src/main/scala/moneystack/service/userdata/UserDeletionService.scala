package moneystack.service.userdata

import zio.*
import zio.metrics.Metric

import moneystack.model.error.UserDeletionError
import moneystack.model.UserDeletion
import moneystack.repository.UserDeletionRepository
import moneystack.repository.UserDeletionRepository.Reservation
import moneystack.service.budget.AttachmentService
import resourceserver.infra.LogContext
import resourceserver.model.jose.Subject

/**
  * Deletes all data of a user who asks for it, in the background: there can be too much of it for
  * one request.
  */
final class UserDeletionService(
    userDeletionRepository: UserDeletionRepository,
    attachmentService: AttachmentService
) {

  import UserDeletionService.*

  /**
    * @param endSharing
    *   also when others lose accounts that the user shared with them
    */
  def request(user: Subject, endSharing: Boolean): IO[UserDeletionError, UserDeletion] =
    for {
      now          <- Clock.instant
      userDeletion <- userDeletionRepository.request(user, endSharing, now, now.plus(Delay))
      _            <- ZIO.logInfo("A user asked us to delete all their data")
    } yield userDeletion

  def find(user: Subject): UIO[Option[UserDeletion]] = userDeletionRepository.find(user)

  /**
    * Works on those whose turn it is. Several servers may do it at once.
    */
  val deleteDue: UIO[Unit] =
    for {
      now   <- Clock.instant
      users <- userDeletionRepository.reserve(UsersAtOnce, now, now.plus(ReservedFor))
      // One that fails comes again when its reservation ends, and doesn't stop the others
      _ <-
        ZIO.foreachDiscard(users)(lease =>
          deleteBatch(lease)
            .timeoutFailCause(
              Cause.die(new java.util.concurrent.TimeoutException("Deletion batch timed out"))
            )(LongestStep)
            .catchAllCause(cause =>
              if (cause.isInterruptedOnly) ZIO.refailCause(cause)
              else
                failedMetric.increment *>
                  ZIO.logErrorCause("The data of a user not deleted, trying again later", cause) @@
                  LogContext.details("user" -> lease.user)
            )
        )
    } yield ()

  private def deleteBatch(lease: Reservation): UIO[Unit] =
    for {
      _ <- Clock.instant
             .flatMap(userDeletionRepository.deleteSome(lease, RowsAtOnce, _))
             .repeatWhile(identity)
      _        <- attachmentService.deleteBatch(lease)
      now      <- Clock.instant
      finished <- userDeletionRepository.finish(lease, now)
      _        <- userDeletionRepository.postpone(lease, now.plus(Delay)).unless(finished)
      _        <- (finishedMetric.increment *> ZIO.logInfo("All data of a user deleted") @@
             LogContext.details("user" -> lease.user)).when(finished)
    } yield ()

}

object UserDeletionService {

  // Longer than any request takes, so none that began before the deletion adds something after it
  private val Delay = 2.minutes

  // The steps together are shorter than the reservation, so that no two servers work on one user
  private val LongestStep = 8.minutes
  private val ReservedFor = 15.minutes

  private val UsersAtOnce = 1
  private val RowsAtOnce  = 1000

  private val finishedMetric = Metric.counterInt("user_deletions_total")
  private val failedMetric   = Metric.counterInt("user_deletions_failed_total")

  val layer: URLayer[UserDeletionRepository & AttachmentService, UserDeletionService] =
    ZLayer.scoped(
      ZIO.fromFunctionZIO {
        (userDeletionRepository: UserDeletionRepository, attachmentService: AttachmentService) =>
          val userDeletionService = UserDeletionService(userDeletionRepository, attachmentService)
          userDeletionService.deleteDue
            .catchAllCause(cause => ZIO.logErrorCause("Data of users not deleted", cause))
            .repeat(Schedule.spaced(30.seconds).jittered)
            .forkScoped
            .as(userDeletionService)
      }
    )

}
