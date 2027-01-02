package moneystack.http.routes.notification

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.error.NotificationApiError
import moneystack.http.request.notification.{given, *}
import moneystack.http.request.JsonBodyReader
import moneystack.http.response.notification.{given, *}
import moneystack.http.response.JsonResponse
import moneystack.http.routes.UserRequestHandler
import moneystack.model.error.NotificationError
import moneystack.model.notification.*
import moneystack.service.notification.NotificationService
import resourceserver.model.token.AccessTokenClaims

/**
  * What the caller should know, and how they want to hear of it, under `/notifications`.
  */
final class NotificationRoutes(notificationService: NotificationService) {

  private val userRequestHandler = UserRequestHandler[NotificationError](NotificationApiError.of)
  import userRequestHandler.*

  private val list = Routes(
    Method.GET / "notifications" -> handler((_: Request) =>
      withUser(user => notificationService.notifications(user).map(JsonResponse.ok(_)))
    ),
    Method.POST / "notifications" / "read" -> handler((_: Request) =>
      withUser(user =>
        notificationService.markAllRead(user).map(count => JsonResponse.ok(Map("read" -> count)))
      )
    ),
    Method.POST / "notifications" / uuid("id") / "read" -> handler((id: UUID, _: Request) =>
      noContent(user => notificationService.markRead(user, NotificationId.assume(id)))
    ),
    Method.DELETE / "notifications" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => notificationService.dismiss(user, NotificationId.assume(id)))
    ),
    Method.GET / "notifications" / "preferences" -> handler((_: Request) =>
      withUser(user => notificationService.preferences(user).map(JsonResponse.ok(_)))
    ),
    Method.PUT / "notifications" / "preferences" -> handler((req: Request) =>
      withBody[UpdateNotificationPreferenceRequest, NotificationPreference](req)(
        (user, updateNotificationPreferenceRequest) =>
          notificationService.savePreference(
            user,
            updateNotificationPreferenceRequest.toNotificationPreference
          )
      )
    )
  )

  private val emailReads = Routes(
    Method.GET / "notifications" / "email" -> handler((_: Request) =>
      withUser(user => notificationService.emailAddress(user).map(orNotFound))
    )
  )

  private val emailWrites = Routes(
    Method.PUT / "notifications" / "email" -> handler((req: Request) =>
      withBody[SetEmailRequest, EmailAddress](req)((user, setEmailRequest) =>
        notificationService.setEmail(user, setEmailRequest.email)
      )
    ),
    Method.POST / "notifications" / "email" / "verification" -> handler((req: Request) =>
      withUser(user =>
        JsonBodyReader
          .read[VerifyEmailRequest](req)
          .flatMap(verifyEmailRequest =>
            notificationService
              .verifyEmail(user, verifyEmailRequest.code)
              .mapBoth(errorResponse, _ => Response.status(Status.NoContent))
          )
      )
    ),
    Method.DELETE / "notifications" / "email" -> handler((_: Request) =>
      noContent(notificationService.removeEmail)
    )
  )

  private val pushReads = Routes(
    Method.GET / "notifications" / "push-key" -> handler((_: Request) =>
      withUser(_ =>
        ZIO.succeed(orNotFound(notificationService.vapidPublicKey.map(PushKeyResponse(_))))
      )
    ),
    Method.GET / "notifications" / "push-subscriptions" -> handler((_: Request) =>
      withUser(user => notificationService.pushDevices(user).map(JsonResponse.ok(_)))
    )
  )

  private val pushWrites = Routes(
    Method.POST / "notifications" / "push-subscriptions" -> handler((req: Request) =>
      withBody[CreatePushSubscriptionRequest, PushDevice](req, Status.Created)(
        (user, createPushSubscriptionRequest) =>
          notificationService.subscribe(user, createPushSubscriptionRequest.toNewPushSubscription)
      )
    ),
    Method.DELETE / "notifications" / "push-subscriptions" / uuid("id") -> handler(
      (id: UUID, _: Request) =>
        noContent(user => notificationService.unsubscribe(user, PushSubscriptionId.assume(id)))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] = list ++ emailReads ++ pushReads

  /**
    * Changes where alerts are delivered (email and push subscriptions), so they require fresh
    * revocation checks.
    */
  val sensitiveWriteRoutes: Routes[AccessTokenClaims, Response] = emailWrites ++ pushWrites

}
