package moneystack.job

import java.util.concurrent.TimeoutException

import zio.*
import zio.http.Client

import moneystack.client.resend.ResendClient
import moneystack.client.webpush.WebPushClient
import moneystack.config.NotificationConfig
import moneystack.infra.PublicHttpClient
import moneystack.repository.notification.{DeliveryRepository, ReminderRepository}
import moneystack.service.notification.{DeliveryService, ReminderService}
import resourceserver.infra.{LogContext, PostgresDatabase}

/**
  * Sends emails and push messages as long as it runs (`deploy/notifications`), and looks for
  * payments that are due soon and prices that were reached. Several can run at once.
  */
object NotificationWorker extends JobApp(NotificationConfig.config) {

  def work(notificationConfig: NotificationConfig): RIO[Scope, Unit] =
    for {
      database <- PostgresDatabase.scoped(notificationConfig.database)
      _        <- database.requireTables(List("notification.deliveries", "portfolio.price_alerts"))
      // Users say where their push messages go
      client <- PublicHttpClient
                  .verifying()
                  .build
                  .map(_.get[Client])
      deliveryService = DeliveryService(
                          DeliveryRepository(database),
                          notificationConfig.resend
                            .map(resend =>
                              ResendClient.withLimits(client, resend.apiKey, resend.from)
                            ),
                          notificationConfig.vapidKeys
                            .map(keys => keys -> WebPushClient.withLimits(client, keys))
                        )
      reminderService = ReminderService(ReminderRepository(database))
      workerServer   <- WorkerServer.start(
                        notificationConfig.metrics,
                        Map(
                          "deliver"  -> 5.minutes,
                          "remind"   -> 45.minutes,
                          "clean up" -> 3.hours
                        )
                      )
      _ <- ZIO.logInfo("Sending notifications") @@ LogContext.details(
             "email"   -> notificationConfig.resend.isDefined,
             "webPush" -> notificationConfig.vapidKeys.isDefined
           )
      _ <- repeated("deliver", 10.seconds, DeliveryRepository.ReservationTime)(
             deliveryService.deliver <* deliveryService.refreshBacklogMetrics <* workerServer.beat(
               "deliver"
             )
           )
             .zipParLeft(
               repeated("remind", 15.minutes, 5.minutes)(
                 reminderService.remind <* workerServer.beat("remind")
               )
             )
             .zipParLeft(
               repeated("clean up", 1.hour, 10.minutes)(
                 (deliveryService.cleanUp *> workerServer.beat("clean up")).as(0)
               )
             )
    } yield ()

  // After that something is wrong that a new start, or somebody who sees it, may put right
  private val MaxFailures = 10

  /**
    * One round after the other. The next one follows at once while there is as much to do as one
    * round can hold.
    *
    * @param maxRound
    *   a round that takes longer is interrupted, and counts as failed
    * @param round
    *   answers how much it did
    */
  private[moneystack] def repeated(
      name: String,
      pause: Duration,
      maxRound: Duration
  )(round: UIO[Int]): Task[Nothing] = {
    def next(failures: Int): Task[Nothing] =
      round.disconnect
        .timeoutFail(TimeoutException(s"$name round timed out after $maxRound"))(maxRound)
        .foldCauseZIO(
          cause =>
            if (cause.isInterruptedOnly) ZIO.refailCause(cause)
            else if (failures + 1 >= MaxFailures)
              ZIO.refailCause(cause) // JobApp logs it
            else
              ZIO.logErrorCause("A round failed", cause) @@ LogContext.details("round" -> name) *>
                // Longer than usual, for a database that is starting again
                ZIO.sleep(pause.max(30.seconds)) *> next(failures + 1),
          count =>
            ZIO.sleep(if (count >= DeliveryService.BatchSize) Duration.Zero else pause) *> next(0)
        )
    next(0)
  }

}
