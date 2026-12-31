package moneystack.config

import zio.*
import zio.test.*

import moneystack.testkit.TestPushKeys
import resourceserver.config.SettingReader

object NotificationConfigSpec extends ZIOSpecDefault {

  private val database = Map(
    "DATABASE_HOST"     -> "db.internal",
    "DATABASE_NAME"     -> "api",
    "DATABASE_USER"     -> "api_notifications",
    "DATABASE_PASSWORD" -> "correct, horse"
  )

  private val email =
    Map("RESEND_API_KEY" -> "re_12345678", "RESEND_FROM_EMAIL" -> "us@example.com")

  private val webPush = Map(
    "VAPID_PUBLIC_KEY"  -> TestPushKeys.vapidPublicKey,
    "VAPID_PRIVATE_KEY" -> TestPushKeys.vapidPrivateKey,
    "VAPID_SUBJECT"     -> "mailto:us@example.com"
  )

  private def load(settings: Map[String, String]) =
    ConfigProvider.fromMap(settings).load(NotificationConfig.config)

  private def refused(settings: Map[String, String]) =
    load(settings).flip.map(SettingReader.describeErrors(_).map((settingName, _) => settingName))

  def spec = suite("NotificationConfig")(
    test("emails and push messages can each be left out, and no secret is printed") {
      for {
        neither <- load(database)
        both    <- load(database ++ email ++ webPush)
      } yield assertTrue(
        neither.resend.isEmpty,
        neither.vapidKeys.isEmpty,
        both.resend.isDefined,
        both.vapidKeys.isDefined,
        List("horse", "re_12345678", TestPushKeys.vapidPrivateKey)
          .forall(!both.toString.contains(_))
      )
    },
    test("names each setting that is missing next to others, or that is wrong") {
      for {
        noSender   <- refused(database ++ email - "RESEND_FROM_EMAIL")
        onlyPublic <-
          refused(database ++ webPush - "VAPID_PRIVATE_KEY" - "VAPID_SUBJECT")
        wrongPair <- refused(database ++ webPush + ("VAPID_PRIVATE_KEY" -> "A" * 43))
        noAddress <- refused(database ++ webPush + ("VAPID_SUBJECT" -> "us"))
        badKey    <- refused(database ++ email + ("RESEND_API_KEY" -> "a b\r\nX: y"))
      } yield assertTrue(
        noSender == List("RESEND_FROM_EMAIL"),
        onlyPublic == List("VAPID_PRIVATE_KEY", "VAPID_SUBJECT"),
        wrongPair == List("VAPID_PRIVATE_KEY"),
        noAddress == List("VAPID_SUBJECT"),
        badKey == List("RESEND_API_KEY")
      )
    }
  )

}
