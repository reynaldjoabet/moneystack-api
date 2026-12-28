package moneystack.http.notification

import java.util.UUID

import zio.*
import zio.http.*

import moneystack.http.{JsonBody, RouteSupport}
import moneystack.model.notification.*
import moneystack.service.notification.NotificationService
import resourceserver.http.error.ApiError
import resourceserver.model.token.AccessTokenClaims

/**
  * What the caller should know, and how they want to hear of it, under `/notifications`.
  */
final class NotificationRoutes(notificationService: NotificationService) {

  private val support = RouteSupport[NotificationError](NotificationRoutes.failed)
  import support.*

  private val list = Routes(
    Method.GET / "notifications" -> handler((_: Request) =>
      withUser(user => notificationService.notifications(user).map(JsonBody.ok(_)))
    ),
    Method.POST / "notifications" / "read" -> handler((_: Request) =>
      withUser(user =>
        notificationService.markAllRead(user).map(count => JsonBody.ok(Map("read" -> count)))
      )
    ),
    Method.POST / "notifications" / uuid("id") / "read" -> handler((id: UUID, _: Request) =>
      noContent(user => notificationService.markRead(user, NotificationId.assume(id)))
    ),
    Method.DELETE / "notifications" / uuid("id") -> handler((id: UUID, _: Request) =>
      noContent(user => notificationService.dismiss(user, NotificationId.assume(id)))
    ),
    Method.GET / "notifications" / "preferences" -> handler((_: Request) =>
      withUser(user => notificationService.preferences(user).map(JsonBody.ok(_)))
    ),
    Method.PUT / "notifications" / "preferences" -> handler((req: Request) =>
      withBody[NotificationPreference, NotificationPreference](req)(
        notificationService.savePreference
      )
    )
  )

  private val email = Routes(
    Method.GET / "notifications" / "email" -> handler((_: Request) =>
      withUser(user => notificationService.emailAddress(user).map(orNotFound))
    ),
    Method.PUT / "notifications" / "email" -> handler((req: Request) =>
      withBody[EmailBody, EmailAddress](req)((user, emailBody) =>
        notificationService.setEmail(user, emailBody.email)
      )
    ),
    Method.POST / "notifications" / "email" / "verification" -> handler((req: Request) =>
      withUser(user =>
        JsonBody
          .read[EmailCodeBody](req)
          .flatMap(emailCodeBody =>
            notificationService
              .verifyEmail(user, emailCodeBody.code)
              .mapBoth(errorResponse, _ => Response.status(Status.NoContent))
          )
      )
    ),
    Method.DELETE / "notifications" / "email" -> handler((_: Request) =>
      noContent(notificationService.removeEmail)
    )
  )

  private val push = Routes(
    Method.GET / "notifications" / "push-key" -> handler((_: Request) =>
      withUser(_ => ZIO.succeed(orNotFound(notificationService.vapidPublicKey.map(PushKey(_)))))
    ),
    Method.GET / "notifications" / "push-subscriptions" -> handler((_: Request) =>
      withUser(user => notificationService.pushDevices(user).map(JsonBody.ok(_)))
    ),
    Method.POST / "notifications" / "push-subscriptions" -> handler((req: Request) =>
      withBody[NewPushSubscription, PushDevice](req, Status.Created)(notificationService.subscribe)
    ),
    Method.DELETE / "notifications" / "push-subscriptions" / uuid("id") -> handler(
      (id: UUID, _: Request) =>
        noContent(user => notificationService.unsubscribe(user, PushSubscriptionId.assume(id)))
    )
  )

  val routes: Routes[AccessTokenClaims, Response] = list ++ email ++ push

}

object NotificationRoutes {

  /**
    * No `case _`: a new error does not compile until it has an answer.
    */
  private def failed(notificationError: NotificationError): ApiError = {
    import NotificationError.*
    notificationError match {
      case NotificationNotFound(_) | PushSubscriptionNotFound(_) =>
        ApiError.Missing(notificationError.toString)
      case WebPushUnavailable       => ApiError.Conflict("Push messages are not set up")
      case TooManyPushSubscriptions => ApiError.Conflict("Too many browsers. Remove one first")
      case TooManyEmailCodes        =>
        ApiError.Conflict("One code a minute, and 5 a day. Try again later")
      case WrongEmailCode => ApiError.Invalid("The code is wrong, too old or was tried too often")
    }
  }

}
