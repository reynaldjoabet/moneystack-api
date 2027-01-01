package moneystack.service.notification

import java.time.{Instant, LocalDate, ZoneOffset}
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.TimeUnit.SECONDS
import java.util.UUID

import zio.*
import zio.http.*
import zio.http.ZClient.Driver
import zio.test.*

import moneystack.client.resend.ResendClient
import moneystack.client.webpush.WebPushClient
import moneystack.model.{Email, Title}
import moneystack.model.notification.*
import moneystack.repository.notification.{
  DeliveryRepository,
  NotificationRepository,
  ReminderRepository
}
import moneystack.repository.UserDatabase
import moneystack.testkit.{TestJobDatabase, TestPushKeys}
import resourceserver.infra.HttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, NonNegativeDuration}
import resourceserver.model.database.PoolSize
import resourceserver.model.jose.Subject
import resourceserver.testkit.TestHttpsServer
import resourceserver.testkit.TestHttpsServer.{Answer, Received}
import com.augustnagro.magnum.*

/**
  * From the outbox to Resend and to a push service, and what is told without anybody doing
  * something. With the database user that the worker has in production.
  */
object DeliverySpec extends ZIOSpecDefault {

  private val anna = Subject.assume("anna")

  private val start = Instant.parse("2026-06-15T12:00:00Z")
  private val today = LocalDate.ofInstant(start, ZoneOffset.UTC)

  private final case class Fixture(
      made: TestJobDatabase,
      job: UserDatabase,
      api: UserDatabase,
      httpClient: HttpClient,
      address: String,
      status: Ref[Int],
      received: ConcurrentLinkedQueue[Received]
  ) {

    val notificationRepository: NotificationRepository = NotificationRepository(api)

    val deliveryService: DeliveryService = DeliveryService(
      DeliveryRepository(job),
      Some(
        ResendClient(
          httpClient,
          Config.Secret("re_secret"),
          Email("us@example.com"),
          HttpsUrl.assume(address)
        )
      ),
      Some(TestPushKeys.vapidKeys -> WebPushClient(httpClient, TestPushKeys.vapidKeys))
    )

    val reminderService: ReminderService = ReminderService(ReminderRepository(job))

    def execute(statement: String): UIO[Unit] =
      made.testDatabase.transact { val _ = Frag(statement, Nil, FragWriter.empty).update.run() }

    def rows(query: String): UIO[List[String]] =
      made.testDatabase.transact(Frag(query, Nil, FragWriter.empty).query[String].run().toList)

    def count(from: String): UIO[Int] = rows(s"SELECT count(*)::text FROM $from").map(_.head.toInt)

    def requests(path: String): Int =
      received.toArray(Array.empty[Received]).count(_.path == path)

    /**
      * An address that is proven, and a browser.
      */
    val reachable: UIO[Unit] = execute(
      "INSERT INTO notification.email_addresses (user_id, email, verified_at, next_attempt_at, requested_at) VALUES ('anna', 'anna@example.com', now(), now(), now())"
    ) *> browser("https://fcm.googleapis.com/x")

    def browser(endpoint: String): UIO[Unit] = notificationRepository
      .subscribe(
        anna,
        PushDevice(PushSubscriptionId(UUID.randomUUID()), Title("Browser"), start),
        NewPushSubscription(
          PushEndpoint.assume(endpoint),
          PushSubscriptionKeys(TestPushKeys.browserKey, TestPushKeys.authSecret),
          None
        ),
        TestPushKeys.vapidPublicKey
      )
      .unit

    def tell(names: String*): UIO[Int] = Clock.instant.flatMap(now =>
      made.testDatabase.transact(
        NotificationRepository.add(
          names.toList.map(name =>
            NewNotification(anna, NotificationKind.PriceAlert, s"Title $name", None, None, name)
          ),
          now
        )
      )
    )

  }

  /**
    * Sends everything to the test server, whatever host was asked for: the database takes no
    * address of a browser that is not one of a push service.
    */
  private def redirected(client: Client, port: Int): Client = {
    val driver = client.driver
    client.copy(driver = new Driver[Any, Scope, Throwable] {

      def request(
          version: Version,
          method: Method,
          url: URL,
          headers: Headers,
          body: Body,
          sslConfig: Option[ClientSSLConfig],
          proxy: Option[Proxy]
      )(implicit trace: Trace): ZIO[Scope, Throwable, Response] =
        driver.request(
          version,
          method,
          url.copy(kind = URL.Location.Absolute(Scheme.HTTPS, "localhost", Some(port))),
          headers,
          body,
          sslConfig,
          proxy
        )

      def socket[Env1 <: Any](
          version: Version,
          url: URL,
          headers: Headers,
          app: WebSocketApp[Env1]
      )(implicit trace: Trace, ev: Scope =:= Scope): ZIO[Env1 & Scope, Throwable, Response] =
        ZIO.die(UnsupportedOperationException("Not needed"))

    })
  }

  // The timers of the client and of the database run every few seconds, so they must not follow the test's clock, which
  // goes on by days
  private val fixture =
    for {
      _        <- TestClock.setTime(start)
      made     <- Live.live(TestJobDatabase.scoped("_notifications", PoolSize(3)))
      status   <- Ref.make(200)
      received <- ZIO.succeed(ConcurrentLinkedQueue[Received]())
      runtime  <- ZIO.runtime[Any]
      server   <- TestHttpsServer.start() { got =>
                  val _ = received.add(got)
                  Some(
                    Answer(
                      Unsafe.unsafe(implicit unsafe => runtime.unsafe.run(status.get).getOrThrow()),
                      ""
                    )
                  )
                }
      client <- Live.live(HttpClient.verifying(server.trust).build)
      job    <- UserDatabase.make(made.job)
      api    <- UserDatabase.make(made.api)
    } yield Fixture(
      made,
      job,
      api,
      HttpClient(
        redirected(client.get[Client], server.port),
        NonNegativeDuration(5, SECONDS),
        ByteLimit(1000)
      ),
      server.url(""),
      status,
      received
    )

  private val states =
    """SELECT channel || ' ' || attempts || ' ' || (delivered_at IS NOT NULL) || ' ' || (failed_at IS NOT NULL) || ' '
      ||| coalesce(last_error, '') FROM notification.deliveries ORDER BY id""".stripMargin

  def spec = suite("Sending notifications")(
    test("a pending deletion stops the worker from recreating notifications") {
      for {
        found <- fixture
        _     <-
          found.execute("INSERT INTO user_deletions (user_id, requested_at, next_step_at) VALUES ('anna', now(), now())")
        added <-
          ReminderRepository(found.job).add(
            List(
              NewNotification(anna, NotificationKind.PriceAlert, "Title", None, None, "pending")
            ),
            start
          )
        rows <- found.count("notification.notifications")
      } yield assertTrue(added == 0, rows == 0)
    },
    test("is told once, and sent by email once, however many workers there are") {
      for {
        found  <- fixture
        _      <- found.reachable
        _      <- found.execute("DELETE FROM notification.push_subscriptions")
        added  <- found.tell((1 to 30).map(_.toString)*)
        twice  <- found.tell("1", "2")
        counts <- ZIO.foreachPar((1 to 4).toList)(_ => found.deliveryService.deliver)
        last   <- found.deliveryService.deliver
        sent   <- found.count("notification.deliveries WHERE delivered_at IS NOT NULL")
        bodies  =
          found.received.toArray(Array.empty[Received]).toList.map(_.headers("idempotency-key"))
      } yield assertTrue(
        (added, twice) == (30, 0),
        counts.sum == 30,
        last == 0,
        sent == 30,
        bodies.distinct.size == 30,
        bodies.size == 30
      )
    },
    test("tries again later and later, and gives up after 8 times") {
      for {
        found <- fixture
        _     <-
          found.execute(
            "INSERT INTO notification.email_addresses (user_id, email, verified_at, next_attempt_at, requested_at) VALUES ('anna', 'anna@example.com', now(), now(), now())"
          )
        _ <- found.tell("a")
        _ <- found.status.set(503)
        // Move only the delivery timestamp, without replaying background timers over several days.
        deliverAt = (at: Instant) =>
                      ZIO.withClock(Clock.ClockJava(java.time.Clock.fixed(at, ZoneOffset.UTC)))(
                        found.deliveryService.deliver
                      )
        first   <- deliverAt(start)
        atOnce  <- deliverAt(start)
        secondAt = start.plusSeconds(7)
        second  <- deliverAt(secondAt)
        middle  <- found.rows(states)
        waits    = List(40.seconds, 3.minutes, 13.minutes, 80.minutes, 8.hours, 21.hours, 2.days)
        rest    <- ZIO.foreach(waits.scanLeft(secondAt)((at, wait) => at.plus(wait)).tail)(deliverAt)
        state   <- found.rows(states)
      } yield assertTrue(
        (first, atOnce, second) == (1, 0, 1),
        middle == List("email 2 false false status 503"),
        rest == List(1, 1, 1, 1, 1, 1, 0),
        state == List("email 8 false true status 503"),
        found.requests("/emails") == 8
      )
    },
    test("a worker that breaks off loses nothing, and one that comes back late changes nothing") {
      for {
        found   <- fixture
        _       <- found.reachable
        _       <- found.execute("DELETE FROM notification.push_subscriptions")
        _       <- found.tell("a")
        lost     = DeliveryRepository(found.job)
        taken   <- lost.reserve(List(NotificationChannel.Email), None, 20, start)
        nothing <- found.deliveryService.deliver
        _       <- TestClock.adjust(121.seconds)
        _       <- found.status.set(500)
        again   <- found.deliveryService.deliver
        now     <- Clock.instant
        _       <- ZIO.foreachDiscard(taken)(lost.recordDelivered(_, now))
        state   <- found.rows(states)
      } yield assertTrue(
        taken.size == 1,
        (nothing, again) == (0, 1),
        state == List("email 2 false false status 500")
      )
    },
    test("a browser that is gone is forgotten, and one that is refused 10 times in a row") {
      for {
        found    <- fixture
        _        <- found.browser("https://fcm.googleapis.com/gone")
        _        <- found.tell("a")
        _        <- found.status.set(410)
        _        <- found.deliveryService.deliver
        gone     <- found.count("notification.push_subscriptions")
        _        <- found.browser("https://fcm.googleapis.com/odd")
        _        <- found.status.set(400)
        _        <- found.tell((1 to 9).map(_.toString)*)
        _        <- found.deliveryService.deliver
        nine     <- found.count("notification.push_subscriptions WHERE rejections = 9")
        _        <- found.status.set(201)
        _        <- found.tell("good")
        _        <- found.deliveryService.deliver
        accepted <- found.count("notification.push_subscriptions WHERE rejections = 0")
        _        <- found.status.set(400)
        _        <- found.tell((11 to 20).map(_.toString)*)
        _        <- found.deliveryService.deliver
        ten      <- found.count("notification.push_subscriptions")
        kept     <- found.count("notification.notifications")
      } yield assertTrue((gone, nine, accepted, ten) == (0, 1, 1, 0), kept == 21)
    },
    test("a browser that knows us by an old key is not sent to, and old messages are given up") {
      for {
        found <- fixture
        _     <- found.browser("https://fcm.googleapis.com/a")
        _     <-
          found.execute("UPDATE notification.push_subscriptions SET vapid_public_key = public_key")
        _     <- found.tell("a")
        none  <- found.deliveryService.deliver
        _     <- TestClock.adjust(49.hours)
        after <- found.deliveryService.deliver
        state <- found.rows(states)
      } yield assertTrue(
        (none, after) == (0, 0),
        found.received.isEmpty,
        state == List("web_push 0 false true too old")
      )
    },
    test("a code is sent once, and again when Resend is down") {
      val code = EmailCode("01234567")
      for {
        found <- fixture
        _     <- found.notificationRepository.setEmail(anna, Email("anna@example.com"), code, start)
        _     <- found.status.set(503)
        first <- found.deliveryService.deliver
        _     <- found.status.set(200)
        soon  <- found.deliveryService.deliver
        _     <- TestClock.adjust(31.seconds)
        again <- found.deliveryService.deliver
        _     <- TestClock.adjust(5.minutes)
        last  <- found.deliveryService.deliver
        got    = found.received.toArray(Array.empty[Received]).toList
      } yield assertTrue(
        (first, soon, again, last) == (1, 0, 1, 0),
        got.size == 2,
        got.forall(_.body.contains("01234567")),
        got.map(_.headers("idempotency-key")).distinct.size == 1
      )
    },
    test("reminds of a payment from the chosen day on, once for each due date") {
      def recurring(title: String, due: LocalDate, days: Int, more: String = "true") =
        s"""INSERT INTO budget.recurring_transactions
           |(id, owner_id, kind, title, account_id, tx_kind, amount_minor, frequency, start_date, remind_days_before, active)
           |SELECT gen_random_uuid(), 'anna', 'bill', '$title', id, 'expense', 1250, 'monthly', '$due', $days, $more
           |FROM budget.accounts""".stripMargin
      for {
        found <- fixture
        _     <-
          found.execute(
            "INSERT INTO budget.accounts (id, owner_id, name, kind, currency) VALUES (gen_random_uuid(), 'anna', 'A', 'cash', 'EUR')"
          )
        _     <- found.execute(recurring("Soon", today.plusDays(3), 3))
        _     <- found.execute(recurring("Today", today, 0))
        _     <- found.execute(recurring("Later", today.plusDays(4), 3))
        _     <- found.execute(recurring("Late", today.minusDays(1), 3))
        _     <- found.execute(recurring("Stopped", today, 3, "false"))
        first <- found.reminderService.remind
        again <- found.reminderService.remind
        _     <- TestClock.adjust(1.day)
        next  <- found.reminderService.remind
        texts <- found.rows(
                   "SELECT title || ': ' || body FROM notification.notifications ORDER BY title"
                 )
      } yield assertTrue(
        (first, again, next) == (2, 0, 1),
        texts == List(
          "Later is due on 2026-06-19: 12.50 EUR",
          "Soon is due on 2026-06-18: 12.50 EUR",
          "Today is due on 2026-06-15: 12.50 EUR"
        )
      )
    },
    test("tells once that a price was reached, by a quote from after the alert") {
      def quote(day: LocalDate, close: String) =
        s"""INSERT INTO portfolio.quotes (asset_id, quote_date, close)
           |SELECT id, '$day', $close FROM portfolio.assets""".stripMargin
      def alert(direction: String, price: String) =
        s"""INSERT INTO portfolio.price_alerts (id, owner_id, asset_id, direction, price, created_at)
           |SELECT gen_random_uuid(), 'anna', id, '$direction', $price, '$start' FROM portfolio.assets""".stripMargin
      for {
        found <- fixture
        id     = UUID.randomUUID()
        _     <-
          found.execute(
            s"INSERT INTO portfolio.assets (id, symbol, name, kind, currency) VALUES ('$id', '${id.toString.replace("-", "")}', 'A', 'equity', 'USD')"
          )
        _ <-
          found.execute(
            s"INSERT INTO portfolio.own_assets (asset_id, owner_id, symbol) VALUES ('$id', 'anna', 'ACME')"
          )
        _      <- found.execute(quote(today.minusDays(1), "200"))
        _      <- found.execute(alert("above", "150"))
        _      <- found.execute(alert("below", "90.50"))
        before <- found.reminderService.remind
        _      <- found.execute(quote(today, "150"))
        at     <- found.reminderService.remind
        again  <- found.reminderService.remind
        _      <- TestClock.adjust(1.day)
        _      <- found.execute(quote(today.plusDays(1), "80"))
        below  <- found.reminderService.remind
        texts  <-
          found.rows(
            "SELECT title || ': ' || body FROM notification.notifications ORDER BY created_at"
          )
      } yield assertTrue(
        (before, at, again, below) == (0, 1, 0, 1),
        texts == List(
          "ACME is above 150 USD: 150 USD on 2026-06-15",
          "ACME is below 90.5 USD: 80 USD on 2026-06-16"
        )
      )
    },
    test("deletes what is older than 90 days") {
      for {
        found <- fixture
        _     <- found.tell("old")
        _     <- found.execute(
               "UPDATE notification.notifications SET created_at = created_at - interval '91 days'"
             )
        _    <- found.tell("new")
        _    <- found.deliveryService.cleanUp
        left <- found.rows("SELECT title FROM notification.notifications")
      } yield assertTrue(left == List("Title new"))
    },
    test("the worker can't see money, nor change where messages go") {
      val attempts = List(
        "SELECT * FROM budget.transactions",
        "SELECT * FROM budget.accounts",
        "SELECT * FROM portfolio.activities",
        "SELECT * FROM portfolio.own_assets",
        "UPDATE notification.email_addresses SET email = 'evil@example.com'",
        "UPDATE notification.email_addresses SET verified_at = now()",
        "UPDATE notification.push_subscriptions SET endpoint = 'x'",
        "INSERT INTO notification.push_subscriptions DEFAULT VALUES",
        "UPDATE notification.notifications SET title = 'x'",
        "UPDATE budget.recurring_transactions SET amount_minor = 1",
        "UPDATE portfolio.price_alerts SET price = 1",
        "INSERT INTO portfolio.quotes DEFAULT VALUES"
      )
      for {
        made   <- TestJobDatabase.scoped("_notifications")
        states <- ZIO.foreach(attempts)(statement => made.refusals(statement).map(statement -> _))
      } yield assertTrue(
        states
          .filterNot((_, found) => found.contains(TestJobDatabase.InsufficientPrivilege))
          .map((statement, _) => statement)
          .isEmpty
      )
    }
  ) @@ TestAspect.withLiveRandom @@ TestAspect.silentLogging @@ TestAspect.timeout(1.minute)

}
