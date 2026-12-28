package moneystack

import zio.*
import zio.http.Client

import moneystack.config.NotificationConfig
import moneystack.repository.notification.{DeliveryRepository, ReminderRepository}
import moneystack.resend.ResendClient
import moneystack.service.notification.{DeliveryService, ReminderService}
import moneystack.webpush.WebPushClient
import resourceserver.infra.{CommonDatabase, CommonHttpClient, LogContext, OutgoingAddresses}

/**
  * Sends emails and push messages as long as it runs (`deploy/notifications`), and looks for
  * payments that are due soon and prices that were reached. Several can run at once.
  */
object NotificationWorker extends JobApp(NotificationConfig.config) {

  def work(notificationConfig: NotificationConfig): RIO[Scope, Unit] =
    for {
      database <- CommonDatabase.scoped(notificationConfig.database)
      _        <- database.requireTables(List("notification.deliveries", "portfolio.price_alerts"))
      // Users say where their push messages go
      client <- CommonHttpClient
                  .verifying(outgoingAddresses = OutgoingAddresses.PublicOnly)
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
      _              <- ZIO.logInfo("Sending notifications") @@ LogContext.details(
             "email"   -> notificationConfig.resend.isDefined,
             "webPush" -> notificationConfig.vapidKeys.isDefined
           )
      _ <- repeated("deliver", 10.seconds)(deliveryService.deliver)
             .zipParLeft(repeated("remind", 15.minutes)(reminderService.remind))
             .zipParLeft(repeated("clean up", 1.hour)(deliveryService.cleanUp.as(0)))
    } yield ()

  // After that something is wrong that a new start, or somebody who sees it, may put right
  private val MaxFailures = 10

  /**
    * One round after the other. The next one follows at once while there is as much to do as one
    * round can hold.
    *
    * @param round
    *   answers how much it did
    */
  private[moneystack] def repeated(
      name: String,
      pause: Duration
  )(round: UIO[Int]): Task[Nothing] = {
    def next(failures: Int): Task[Nothing] =
      round.foldCauseZIO(
        cause =>
          if (cause.isInterrupted) ZIO.refailCause(cause)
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
