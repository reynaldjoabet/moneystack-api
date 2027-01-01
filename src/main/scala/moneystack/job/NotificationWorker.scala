package moneystack.job

import zio.*
import zio.http.Client

import moneystack.client.resend.ResendClient
import moneystack.client.webpush.WebPushClient
import moneystack.config.NotificationConfig
import moneystack.infra.PublicHttpClient
import moneystack.repository.notification.{DeliveryRepository, ReminderRepository}
import moneystack.repository.UserDatabase
import moneystack.service.notification.{DeliveryService, ReminderService}
import resourceserver.infra.{LogContext, PostgresDatabase}

/**
  * Sends emails and push messages as long as it runs (`deploy/notifications`), and looks for
  * payments that are due soon and prices that were reached. Several can run at once.
  */
object NotificationWorker extends JobApp(NotificationConfig.config) {

  def work(notificationConfig: NotificationConfig): RIO[Scope, Unit] =
    for {
      database     <- PostgresDatabase.scoped(notificationConfig.database)
      _            <- database.requireTables(List("notification.deliveries", "portfolio.price_alerts"))
      userDatabase <- UserDatabase.make(database)
      // Users say where their push messages go
      client <- PublicHttpClient
                  .verifying()
                  .build
                  .map(_.get[Client])
      deliveryService = DeliveryService(
                          DeliveryRepository(userDatabase),
                          notificationConfig.resend
                            .map(resend =>
                              ResendClient.withLimits(client, resend.apiKey, resend.from)
                            ),
                          notificationConfig.vapidKeys
                            .map(keys => keys -> WebPushClient.withLimits(client, keys))
                        )
      reminderService = ReminderService(ReminderRepository(userDatabase))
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
      _ <-
        deliveries
          .batches(DeliveryService.BatchSize, Duration.Zero)(
            deliveryService.deliver <* deliveryService.refreshBacklogMetrics <* workerServer.beat(
              "deliver"
            )
          )
          .zipParLeft(reminders.scheduled(reminderService.remind <* workerServer.beat("remind")))
          .zipParLeft(cleanup.scheduled(deliveryService.cleanUp *> workerServer.beat("clean up")))
    } yield ()

  private[job] val deliveries =
    WorkerLoop("deliver", 10.seconds, DeliveryRepository.ReservationTime)

  private[job] val reminders = WorkerLoop("remind", 15.minutes, 5.minutes)
  private val cleanup        = WorkerLoop("clean up", 1.hour, 10.minutes)

}
