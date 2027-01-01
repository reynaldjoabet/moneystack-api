package moneystack.http

import zio.*
import zio.test.*

import moneystack.model.notification.NotificationKind
import moneystack.testkit.{TestApiServer, TestPushKeys, TestUser}
import resourceserver.testkit.{TestDatabase, TestResourceServer}
import resourceserver.testkit.TestHttpClient.Reply
import com.augustnagro.magnum.*

/**
  * What users do with their notifications, and how they say where to send them.
  */
object NotificationSpec extends ZIOSpecDefault {

  private val Scopes =
    "notifications:read notifications:write budget:read budget:write portfolio:read portfolio:write"

  private def id(reply: Reply): String =
    """"id":"([^"]+)"""".r
      .findFirstMatchIn(reply.body)
      .flatMap(m => Option(m.group(1)))
      .getOrElse("")

  private def subscription(endpoint: String) =
    s"""{"endpoint":"$endpoint","expirationTime":null,
       |"keys":{"p256dh":"${TestPushKeys.browserKey}","auth":"${TestPushKeys.authSecret}"},"label":"Laptop"}""".stripMargin

  private val browser = subscription("https://fcm.googleapis.com/fcm/send/one")

  private final case class Fixture(database: TestDatabase, server: TestResourceServer) {

    def user(name: String): TestUser = TestUser(server, name, Scopes)

    /**
      * What was sent to the address of the user, which only the owner of the address should know.
      */
    def code(user: String): UIO[String] =
      database.transact(
        sql"SELECT code FROM notification.email_addresses WHERE user_id = $user"
          .query[Option[String]]
          .run()
          .head
          .getOrElse("")
      )

    def execute(statement: String): UIO[Unit] =
      database.transact { val _ = Frag(statement, Nil, FragWriter.empty).update.run() }

    def count(from: String): UIO[Int] =
      database.transact(
        Frag(s"SELECT count(*)::int4 FROM $from", Nil, FragWriter.empty).query[Int].run().head
      )

    /**
      * Anna offers an account to somebody, who gets a notification.
      */
    def invite(owner: String, member: String): Task[Unit] =
      for {
        budgetAccount <-
          user(owner)(
            "POST",
            "/budget/accounts",
            """{"name":"Click evil.example","kind":"cash","currency":"USD"}"""
          )
        _ <- user(owner)(
               "POST",
               s"/budget/accounts/${id(budgetAccount)}/shares",
               s"""{"userId":"$member"}"""
             )
      } yield ()

  }

  private val fixture =
    for {
      database <- TestDatabase.scoped()
      server   <- TestApiServer.start(Some(database))
    } yield Fixture(database, server)

  def spec = suite("Notifications")(
    test("an invitation is told once a day, without the text of the stranger, and can be read") {
      for {
        found  <- fixture
        ben     = found.user("ben")
        empty  <- ben("GET", "/notifications")
        _      <- found.invite("anna", "ben")
        _      <- found.invite("anna", "ben")
        _      <- found.invite("carl", "ben")
        listed <- ben("GET", "/notifications")
        first   = id(listed)
        read   <- ben("POST", s"/notifications/$first/read")
        all    <- ben("POST", "/notifications/read")
        gone   <- ben("DELETE", s"/notifications/$first")
        again  <- ben("DELETE", s"/notifications/$first")
        rest   <- ben("GET", "/notifications")
        anna   <- found.user("anna")("GET", "/notifications")
      } yield assertTrue(
        empty.body == "[]",
        listed.body.split(""""kind":"invitation"""").length == 3,
        !listed.body.contains("evil"),
        read.status == 204,
        all.body == """{"read":1}""",
        (gone.status, again.status) == (204, 404),
        rest.body.contains("readAt"),
        !rest.body.contains(first),
        anna.body == "[]"
      )
    },
    test("nothing is stored for a user who wants to hear nothing of a kind") {
      for {
        found   <- fixture
        ben      = found.user("ben")
        usual   <- ben("GET", "/notifications/preferences")
        silence <-
          ben(
            "PUT",
            "/notifications/preferences",
            """{"kind":"invitation","inApp":false,"email":false,"webPush":false}"""
          )
        _    <- found.invite("anna", "ben")
        none <- found.count("notification.notifications")
        // A push message leads to the app
        push <-
          ben(
            "PUT",
            "/notifications/preferences",
            """{"kind":"invitation","inApp":false,"email":false,"webPush":true}"""
          )
      } yield assertTrue(
        usual.body.split(""""inApp":true,"email":true,"webPush":true""").length ==
          NotificationKind.values.length + 1,
        silence.status == 200,
        none == 0,
        push.body.contains(""""inApp":true""")
      )
    },
    test("an address counts after its code was typed in, which works once") {
      for {
        found    <- fixture
        ben       = found.user("ben")
        none     <- ben("GET", "/notifications/email")
        set      <- ben("PUT", "/notifications/email", """{"email":"ben@example.com"}""")
        code     <- found.code("ben")
        _        <- found.invite("anna", "ben")
        unproven <- found.count("notification.deliveries")
        right    <- ben("POST", "/notifications/email/verification", s"""{"code":"$code"}""")
        twice    <- ben("POST", "/notifications/email/verification", s"""{"code":"$code"}""")
        shown    <- ben("GET", "/notifications/email")
        _        <- found.invite("carl", "ben")
        proven   <- found.count("notification.deliveries WHERE channel = 'email'")
        removed  <- ben("DELETE", "/notifications/email")
        after    <- ben("GET", "/notifications/email")
      } yield assertTrue(
        none.status == 404,
        set.body == """{"email":"ben@example.com","verified":false}""",
        !set.body.contains(code),
        code.length == 8,
        unproven == 0,
        (right.status, twice.status) == (204, 400),
        shown.body == """{"email":"ben@example.com","verified":true}""",
        proven == 1,
        removed.status == 204,
        after.status == 404
      )
    },
    test("a code can't be guessed: 5 tries, also at once, and not after 30 minutes") {
      for {
        found <- fixture
        ben    = found.user("ben")
        _     <- ben("PUT", "/notifications/email", """{"email":"victim@example.com"}""")
        code  <- found.code("ben")
        wrong  = if (code == "00000000") "00000001" else "00000000"
        verify = (text: String) =>
                   ben("POST", "/notifications/email/verification", s"""{"code":"$text"}""")
        guesses <- ZIO.foreachPar((1 to 12).toList)(_ => verify(wrong)).withParallelism(4)
        late    <- verify(code)
        tries   <- found.database.transact(
                   sql"SELECT tries FROM notification.email_addresses".query[Int].run().head
                 )
        _ <- found.user("carl")("PUT", "/notifications/email", """{"email":"c@example.com"}""")
        _ <-
          found.execute(
            "UPDATE notification.email_addresses SET code_expires_at = now() - interval '1 second' WHERE user_id = 'carl'"
          )
        old     <- found.code("carl")
        expired <- found.user("carl")(
                     "POST",
                     "/notifications/email/verification",
                     s"""{"code":"$old"}"""
                   )
      } yield assertTrue(
        guesses.forall(_.status == 400),
        tries == 5,
        late.status == 400,
        expired.status == 400
      )
    },
    test("one code a minute and 5 a day, however often the address is removed") {
      val body = """{"email":"victim@example.com"}"""
      for {
        found   <- fixture
        ben      = found.user("ben")
        atOnce  <- ZIO.foreachPar((1 to 6).toList)(_ => ben("PUT", "/notifications/email", body))
        _       <- ben("DELETE", "/notifications/email")
        removed <- ben("PUT", "/notifications/email", body)
        // As if a minute had passed, but never into the day before
        later =
          found.execute(
            "UPDATE notification.email_addresses SET requested_at = greatest(now() - interval '61 seconds', date_trunc('day', now(), 'UTC'))"
          ) *> ben("PUT", "/notifications/email", body)
        more <- ZIO.foreach((1 to 5).toList)(_ => later)
        _    <- found.execute(
               "UPDATE notification.email_addresses SET requested_at = now() - interval '1 day'"
             )
        nextDay <- ben("PUT", "/notifications/email", body)
      } yield assertTrue(
        atOnce.count(_.status == 200) == 1,
        atOnce.count(_.status == 409) == 5,
        removed.status == 409,
        more.map(_.status) == List(200, 200, 200, 200, 409),
        nextDay.status == 200
      )
    } @@ TestAspect.flaky(2), // In the first minute of a day, UTC, the codes come too soon after each other
    test("a browser that somebody else uses now gets nothing more of the one before") {
      for {
        found  <- fixture
        ben     = found.user("ben")
        carl    = found.user("carl")
        key    <- ben("GET", "/notifications/push-key")
        added  <- ben("POST", "/notifications/push-subscriptions", browser)
        again  <- ben("POST", "/notifications/push-subscriptions", browser)
        _      <- found.invite("anna", "ben")
        before <- found.count("notification.deliveries")
        taken  <- carl("POST", "/notifications/push-subscriptions", browser)
        after  <- found.count("notification.deliveries")
        bens   <- ben("GET", "/notifications/push-subscriptions")
        carls  <- carl("GET", "/notifications/push-subscriptions")
        off    <- carl("DELETE", s"/notifications/push-subscriptions/${id(taken)}")
      } yield assertTrue(
        key.body == s"""{"publicKey":"${TestPushKeys.vapidPublicKey}"}""",
        added.status == 201,
        id(added) == id(again),
        (before, after) == (1, 0),
        bens.body == "[]",
        carls.body.contains(""""label":"Laptop""""),
        // Whoever knows it can send to the browser
        !carls.body.contains("fcm.googleapis.com"),
        off.status == 204
      )
    },
    test("refuses an address that is not a push service, and more than 10 browsers") {
      for {
        found  <- fixture
        ben     = found.user("ben")
        inside <- ZIO.foreach(
                    List(
                      "https://169.254.169.254/latest/meta-data",
                      "https://db.internal/",
                      "http://fcm.googleapis.com/a",
                      "https://fcm.googleapis.com@db.internal/a"
                    )
                  )(url => ben("POST", "/notifications/push-subscriptions", subscription(url)))
        many <- ZIO.foreachPar((1 to 12).toList)(n =>
                  ben(
                    "POST",
                    "/notifications/push-subscriptions",
                    subscription(s"https://fcm.googleapis.com/$n")
                  )
                )
      } yield assertTrue(
        inside.map(_.status) == List(400, 400, 400, 400),
        many.count(_.status == 201) == 10,
        many.count(_.status == 409) == 2
      )
    },
    test("price alerts are made for an asset that the user sees, 100 at most") {
      for {
        found <- fixture
        ben    = found.user("ben")
        asset <- ben(
                   "POST",
                   "/portfolio/assets",
                   """{"symbol":"A","name":"A","kind":"equity","currency":"USD"}"""
                 ).map(id)
        body  = (price: String) => s"""{"assetId":"$asset","direction":"below","price":$price}"""
        made <- ben("POST", "/portfolio/price-alerts", body("10.5"))
        odd  <- ZIO.foreach(List("0", "-1", "0.12345678901"))(price =>
                 ben("POST", "/portfolio/price-alerts", body(price))
               )
        // Two at once for one place
        _ <-
          found.execute(
            s"INSERT INTO portfolio.price_alerts (id, owner_id, asset_id, direction, price, created_at) SELECT gen_random_uuid(), 'ben', '$asset', 'above', 1, now() FROM generate_series(1, 98)"
          )
        last <-
          ZIO.foreachPar((1 to 4).toList)(_ => ben("POST", "/portfolio/price-alerts", body("1")))
        deleted <- ben("DELETE", s"/portfolio/price-alerts/${id(made)}")
        twice   <- ben("DELETE", s"/portfolio/price-alerts/${id(made)}")
      } yield assertTrue(
        made.status == 201,
        odd.map(_.status) == List(400, 400, 400),
        last.map(_.status).sorted == List(201, 409, 409, 409),
        (deleted.status, twice.status) == (204, 404)
      )
    },
    test("without a key, browsers can't subscribe") {
      for {
        server <- TestApiServer.start(vapidPublicKey = None)
        ben     = TestUser(server, "ben", Scopes)
        key    <- ben("GET", "/notifications/push-key")
        added  <- ben("POST", "/notifications/push-subscriptions", browser)
      } yield assertTrue((key.status, added.status) == (404, 409))
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.withLiveRandom @@ TestAspect.silentLogging

}
