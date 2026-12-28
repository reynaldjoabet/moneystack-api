package moneystack.banks

import java.time.{Instant, LocalDate}
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.TimeUnit.SECONDS
import java.util.Base64

import zio.*
import zio.http.{Client, ClientSSLConfig}
import zio.test.*

import moneystack.akahu.AkahuClient
import moneystack.banks.BankClient.{Failure, WantedAccount}
import moneystack.http.PublicHttpClient
import moneystack.lunchflow.LunchFlowClient
import moneystack.model.budget.*
import moneystack.monobank.MonobankClient
import moneystack.simplefin.SimpleFinClient
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}
import resourceserver.testkit.TestHttpsServer
import resourceserver.testkit.TestHttpsServer.{Answer, Received}

/**
  * What the providers are asked, and what is made of their answers. The answers have the form that
  * the documentation of each provider shows.
  */
object BankClientSpec extends ZIOSpecDefault {

  // Days and moments have none
  private given CanEqual[Any, Any] = CanEqual.derived

  private final case class Fixture(
      address: String,
      httpClient: CommonHttpClient,
      received: ConcurrentLinkedQueue[Received]
  ) {

    def got: List[Received] = received.toArray(Array.empty[Received]).toList
    def url: HttpsUrl       = HttpsUrl.assume(address)

  }

  private def fixture(
      verifying: ClientSSLConfig => TaskLayer[Client] = CommonHttpClient.verifying(_)
  )(
      answer: Received => Answer
  ) =
    for {
      received        <- ZIO.succeed(ConcurrentLinkedQueue[Received]())
      testHttpsServer <- TestHttpsServer.start() { got =>
                           val _ = received.add(got)
                           Some(answer(got))
                         }
      client <- verifying(testHttpsServer.trust).build
    } yield Fixture(
      testHttpsServer.url(""),
      CommonHttpClient(client.get[Client], PositiveDuration(5, SECONDS), ByteLimit(100000)),
      received
    )

  private def tokens(token: String, appToken: Option[String] = None) =
    ZIO.fromEither(BankTokens.either(token, appToken)).mapError(RuntimeException(_))

  private def encoded(text: String) = Base64.getEncoder.encodeToString(text.getBytes)

  private val now  = Instant.parse("2026-06-30T12:00:00Z")
  private val from = Instant.parse("2026-06-20T00:00:00Z")

  private def wanted(id: ProviderAccountId, start: Instant = from) = List(WantedAccount(id, start))

  private def epoch(text: String) = Instant.parse(text).getEpochSecond

  private val simpleFin = suite("SimpleFIN")(
    test("claims the address once, and sends the password only in a header") {
      for {
        found <-
          fixture()(received =>
            if (received.method == "POST")
              Answer(200, s"https://user:p%40ss@localhost:${received.headers("host").split(':')(1)}/simplefin\n")
            else Answer(200, """{"errlist":[],"accounts":[]}""")
          )
        client     = SimpleFinClient(found.httpClient)
        given0    <- tokens(encoded(s"${found.address}/claim/abc"))
        connected <- client.connect(given0)
        accounts  <- client.accounts(connected.bankTokens)
        got        = found.got
      } yield assertTrue(
        connected.accounts.isEmpty,
        accounts.isEmpty,
        got.map(received => (received.method, received.path, received.body)) == List(
          ("POST", "/claim/abc", ""),
          ("GET", "/simplefin/accounts", "")
        ),
        got.lastOption.map(_.query).contains("version=2&balances-only=1"),
        got.lastOption
          .flatMap(_.headers.get("authorization"))
          .contains(s"Basic ${encoded("user:p@ss")}")
      )
    },
    test("a used token, one that is no address, and a wrong answer") {
      for {
        used     <- fixture()(_ => Answer(403, "used"))
        busy     <- fixture()(_ => Answer(429, "", Map("Retry-After" -> "60")))
        strange  <- fixture()(_ => Answer(200, "http://user:pass@example.com/simplefin"))
        token     = (found: Fixture) => tokens(encoded(s"${found.address}/claim/abc"))
        refused  <- token(used).flatMap(SimpleFinClient(used.httpClient).connect(_).flip)
        waiting  <- token(busy).flatMap(SimpleFinClient(busy.httpClient).connect(_).flip)
        wrong    <- token(strange).flatMap(SimpleFinClient(strange.httpClient).connect(_).flip)
        noTokens <- ZIO.foreach(
                      List(
                        "!!!",
                        encoded("http://example.com/claim"),
                        encoded("https://user:pass@example.com/claim"),
                        encoded("file:///etc/passwd")
                      )
                    )(text =>
                      tokens(text).flatMap(SimpleFinClient(used.httpClient).connect(_).flip)
                    )
      } yield assertTrue(
        refused == Failure.TokensRefused,
        waiting == Failure.TooManyRequests(Some(60.seconds)),
        wrong == Failure.Malformed("No address with a password"),
        noTokens.forall(_ == Failure.TokensRefused),
        used.got.size == 1
      )
    },
    test("an address inside our network is never called, neither for the claim nor afterwards") {
      for {
        found        <- fixture(PublicHttpClient.verifying(_))(_ => Answer(200, "secret"))
        client        = SimpleFinClient(found.httpClient)
        claim        <- tokens(encoded(s"${found.address}/claim/abc"))
        access       <- tokens(found.address.replace("https://", "https://user:pass@"))
        claimed      <- client.connect(claim).flip
        asked        <- client.accounts(access).flip
        isUnreachable = (failure: Failure) =>
                          failure match {
                            case Failure.Unreachable(CommonHttpClient.Failure.NoAnswer(_)) => true
                            case _                                                         => false
                          }
      } yield assertTrue(isUnreachable(claimed), isUnreachable(asked), found.got.isEmpty)
    },
    test("reads accounts, without those in what is no currency") {
      for {
        found <- fixture()(_ =>
                   Answer(
                     200,
                     s"""{"errlist":[],
          "connections":[{"conn_id":"C1","name":"My Bank - Jill","org_id":"O"}],
          "accounts":[
            {"id":"A1","name":"Savings\\u202e","conn_id":"C1","currency":"usd","balance":"-100.235","available-balance":"75.23","balance-date":978366153},
            {"id":"Demo Savings é","name":" ","currency":"EUR","balance":"1e99999"},
            {"id":"A3","name":"Miles","currency":"https://example.com/miles","balance":"5"}]}"""
                   )
                 )
        access   <- tokens(found.address.replace("https://", "https://user:pass@"))
        accounts <- SimpleFinClient(found.httpClient).accounts(access)
      } yield assertTrue(
        accounts.map(account =>
          (
            account.id.value: String,
            account.name: String,
            account.institution.map(name => name: String)
          )
        ) == List(("A1", "Savings", Some("My Bank - Jill")), ("Demo Savings é", "Account", None)),
        accounts.map(_.currency: String) == List("USD", "EUR"),
        accounts.map(_.balanceMinor) == List(Some(-10024L), None)
      )
    },
    test("reads transactions of all accounts at once, for at most 44 days, without pending ones") {
      val start = Instant.parse("2026-01-01T00:00:00Z")
      for {
        found <-
          fixture()(_ =>
            Answer(
              200,
              s"""{"errlist":[],"accounts":[{"id":"A 1","name":"S","currency":"USD","balance":"1",
          "transactions":[
            {"id":"T1","posted":${epoch("2026-01-05T12:00:00Z")},"transacted_at":${epoch(
                  "2026-01-03T12:00:00Z"
                )},"amount":"-33.43","description":"Uncle Frank's"},
            {"id":"T2","posted":0,"amount":"5","description":"pending"},
            {"id":"T3","posted":${epoch(
                  "2026-01-06T12:00:00Z"
                )},"amount":"6","description":"P","pending":true},
            {"id":"T4","posted":${epoch(
                  "2026-01-07T12:00:00Z"
                )},"transacted_at":0,"amount":"7.5","description":"In"}]},
            {"id":"A2","name":"S","currency":"USD","balance":"1"}]}"""
            )
          )
        access     <- tokens(found.address.replace("https://", "https://user:pass@"))
        statements <- SimpleFinClient(found.httpClient).transactions(
                        access,
                        List(
                          WantedAccount(ProviderAccountId("A1"), start),
                          WantedAccount(ProviderAccountId("A2"), start.plusSeconds(60L)),
                          WantedAccount(ProviderAccountId("A3"), now)
                        ),
                        now
                      )
        until = start.plus(44.days)
      } yield assertTrue(
        found.got.map(_.query) == List(
          s"version=2&start-date=${start.getEpochSecond}&end-date=${until.getEpochSecond + 1}&account=A1&account=A2"
        ),
        // "A 1" is not what we asked for
        statements.accountStatements.map(statement =>
          (statement.id.value: String, statement.until)
        ) ==
          List(("A2", until))
      )
    },
    test("takes the day of the purchase, and leaves out accounts that are not complete") {
      for {
        found <- fixture()(_ =>
                   Answer(
                     200,
                     s"""{
          "errlist":[{"code":"con.auth","msg":"Log in\\u0007 again","conn_id":"C2"},{"code":"act.missingdata","msg":"M","account_id":"A3"}],
          "accounts":[
            {"id":"A1","name":"S","conn_id":"C1","currency":"USD","balance":"1","transactions":[
              {"id":"T1","posted":${epoch("2026-06-25T12:00:00Z")},"transacted_at":${epoch(
                         "2026-06-23T12:00:00Z"
                       )},"amount":"-33.43","description":"Uncle Frank's","payee":"Frank"},
              {"id":"T2","posted":0,"amount":"5","description":"pending"},
              {"id":"T3","posted":${epoch("2026-06-26T12:00:00Z")},"amount":"6","pending":true},
              {"id":"T4","posted":${epoch(
                         "2026-06-27T12:00:00Z"
                       )},"transacted_at":0,"amount":"7.5"}]},
            {"id":"A2","name":"S","conn_id":"C2","currency":"USD","balance":"1"},
            {"id":"A3","name":"S","conn_id":"C1","currency":"USD","balance":"1"}]}"""
                   )
                 )
        access     <- tokens(found.address.replace("https://", "https://user:pass@"))
        statements <-
          SimpleFinClient(found.httpClient).transactions(
            access,
            List("A1", "A2", "A3").map(id => WantedAccount(ProviderAccountId.assume(id), from)),
            now
          )
      } yield assertTrue(
        statements.accountStatements == List(
          BankClient.AccountStatement(
            ProviderAccountId("A1"),
            List(
              ProviderTransaction(
                ProviderTransactionId("T1"),
                LocalDate.of(2026, 6, 23),
                BigDecimal("-33.43"),
                "Uncle Frank's",
                Some("Frank")
              ),
              ProviderTransaction(
                ProviderTransactionId("T4"),
                LocalDate.of(2026, 6, 27),
                BigDecimal("7.5"),
                "",
                None
              )
            ),
            now
          )
        ),
        statements.bankLoginNeeded,
        statements.detail.contains("Log in again")
      )
    },
    test("a bank that has waited for a login for long doesn't stop the accounts of the others") {
      val longAgo = now.minus(100.days)
      for {
        found <- fixture()(_ =>
                   Answer(
                     200,
                     """{"errlist":[{"code":"con.auth","msg":"Log in","conn_id":"C2"}],"accounts":[
            {"id":"A1","name":"S","conn_id":"C1","currency":"USD","balance":"1"},
            {"id":"A2","name":"S","conn_id":"C2","currency":"USD","balance":"1"}]}"""
                   )
                 )
        access     <- tokens(found.address.replace("https://", "https://user:pass@"))
        client      = SimpleFinClient(found.httpClient)
        old         = wanted(ProviderAccountId("A2"), longAgo)
        recent      = wanted(ProviderAccountId("A1"))
        statements <- client.transactions(access, old ++ recent, now)
        rest       <- client.transactions(access, recent, now)
      } yield assertTrue(
        // Only the old one was asked for, so the other one didn't fail
        statements.accountStatements.isEmpty,
        statements.failedAccountIds == List(ProviderAccountId("A2")),
        rest.accountStatements.map(_.id) == List(ProviderAccountId("A1")),
        rest.failedAccountIds.isEmpty
      )
    },
    test("tokens that the server doesn't know any more, which it can say in two ways") {
      for {
        inBody <- fixture()(_ =>
                    Answer(200, """{"errlist":[{"code":"gen.auth","msg":"No"}],"accounts":[]}""")
                  )
        asStatus <- fixture()(_ => Answer(403, "no"))
        failures <- ZIO.foreach(List(inBody, asStatus))(found =>
                      tokens(found.address.replace("https://", "https://user:pass@"))
                        .flatMap(SimpleFinClient(found.httpClient).accounts(_).flip)
                    )
      } yield assertTrue(failures.forall(_ == Failure.TokensRefused))
    }
  )

  private val lunchFlow = suite("Lunch Flow")(
    test("reads accounts and transactions with the key in a header") {
      for {
        found <- fixture()(received =>
                   if (received.path == "/accounts")
                     Answer(
                       200,
                       """{"accounts":[{"id":7,"name":"Main","institution_name":"Bank","institution_logo":null,"provider":"p","currency":"EUR","status":"ACTIVE"},{"id":8,"name":"No currency","institution_name":"Bank","provider":"p"}],"total":2}"""
                     )
                   else
                     Answer(
                       200,
                       """{"transactions":[
                       {"id":"T1","accountId":7,"amount":-12.5,"currency":"EUR","date":"2026-06-21","merchant":"Shop","description":"SHOP 123"},
                       {"id":null,"accountId":7,"amount":-1,"currency":"EUR","date":"2026-06-22"},
                       {"id":"T2","accountId":7,"amount":3,"currency":"EUR","date":"2026-06-19","description":"before"}],"total":3}"""
                     )
                 )
        client      = LunchFlowClient(found.httpClient, found.url)
        bankTokens <- tokens("key")
        connected  <- client.connect(bankTokens)
        statements <- client.transactions(bankTokens, wanted(ProviderAccountId("7")), now)
      } yield assertTrue(
        connected.accounts.map(
          _.map(account => (account.id.value: String, account.currency: String))
        )
          == Some(List(("7", "EUR"))),
        found.got.map(_.path) == List("/accounts", "/accounts/7/transactions"),
        found.got.forall(_.headers.get("x-api-key").contains("key")),
        statements.accountStatements == List(
          BankClient.AccountStatement(
            ProviderAccountId("7"),
            List(
              ProviderTransaction(
                ProviderTransactionId("T1"),
                LocalDate.of(2026, 6, 21),
                BigDecimal("-12.5"),
                "SHOP 123",
                Some("Shop")
              )
            ),
            now
          )
        )
      )
    }
  )

  private val monobank = suite("Monobank")(
    test("reads accounts and transactions, whose days are those of Kyiv") {
      for {
        found <-
          fixture()(received =>
            if (received.path == "/personal/client-info")
              Answer(
                200,
                """{"clientId":"c","name":"N","accounts":[{"id":"M1","sendId":"s","balance":-500,"creditLimit":0,"type":"black","currencyCode":980,"cashbackType":"UAH","maskedPan":["537541******1234"],"iban":"UA"},{"id":"M2","balance":1,"currencyCode":1}],"jars":[]}"""
              )
            else
              Answer(
                200,
                s"""[{"id":"T1","time":${epoch(
                    "2026-06-21T22:30:00Z"
                  )},"description":"Кава","mcc":5814,"hold":true,"amount":-9500,"operationAmount":-9500,"currencyCode":980,"balance":1,"comment":"Дякую"}]"""
              )
          )
        client      = MonobankClient(found.httpClient, found.url)
        bankTokens <- tokens("token")
        connected  <- client.connect(bankTokens)
        statements <- client.transactions(
                        bankTokens,
                        wanted(ProviderAccountId("M1"), now.minus(100.days)),
                        now
                      )
        start = now.minus(100.days)
      } yield assertTrue(
        connected.accounts.map(
          _.map(account => (account.name: String, account.currency: String, account.balanceMinor))
        )
          == Some(List(("Black 1234", "UAH", Some(-500L)))),
        found.got.lastOption
          .map(_.path)
          .contains(
            s"/personal/statement/M1/${start.getEpochSecond}/${start.plus(31.days).getEpochSecond}"
          ),
        found.got.forall(_.headers.get("x-token").contains("token")),
        statements.accountStatements.map(_.until) == List(start.plus(31.days)),
        statements.accountStatements.flatMap(_.transactions) == List(
          ProviderTransaction(
            ProviderTransactionId("T1"),
            LocalDate.of(2026, 6, 22),
            BigDecimal("-95"),
            "Кава",
            None,
            Some("Дякую")
          )
        )
      )
    },
    test("asks for older ones when an answer has as many as it can hold") {
      def page(first: Int, count: Int) = (first until first + count)
        .map(n => s"""{"id":"T$n","time":${now.getEpochSecond - n},"amount":-1}""")
        .mkString("[", ",", "]")
      for {
        found <- fixture()(received =>
                   Answer(
                     200,
                     if (received.path.endsWith(s"/${now.getEpochSecond}")) page(0, 500)
                     else page(499, 3)
                   )
                 )
        bankTokens <- tokens("token")
        statements <- MonobankClient(found.httpClient, found.url, 10.millis)
                        .transactions(bankTokens, wanted(ProviderAccountId("M1")), now)
        ids = statements.accountStatements.flatMap(_.transactions).map(_.id.value: String)
      } yield assertTrue(
        found.got.map(_.path.split('/').last) ==
          List(now.getEpochSecond.toString, (now.getEpochSecond - 499).toString),
        ids.distinct.size == 502
      )
    }
  )

  private val akahu = suite("Akahu")(
    test("reads every page with both tokens, and the days are those of New Zealand") {
      for {
        found <-
          fixture()(received =>
            if (received.path == "/accounts")
              Answer(
                200,
                """{"success":true,"items":[{"_id":"acc_1","name":"Everyday","type":"CHECKING","status":"ACTIVE","balance":{"current":10.5,"available":1,"currency":"NZD"},"connection":{"_id":"c","name":"ANZ"}},{"_id":"acc_2","name":"Old","type":"CHECKING","status":"INACTIVE","balance":{"current":1,"currency":"NZD"}}]}"""
              )
            else if (received.query.contains("cursor=next"))
              Answer(
                200,
                """{"success":true,"items":[{"_id":"t2","_account":"acc_1","date":"2026-06-25T12:00:00.000Z","description":"IN","amount":5,"type":"CREDIT"}],"cursor":{"next":null}}"""
              )
            else
              Answer(
                200,
                """{"success":true,"items":[{"_id":"t1","_account":"acc_1","date":"2026-06-24T12:00:00.000Z","description":"COUNTDOWN","amount":-3.2,"type":"EFTPOS","merchant":{"_id":"m","name":"Countdown"}}],"cursor":{"next":"next"}}"""
              )
          )
        client      = AkahuClient(found.httpClient, found.url)
        bankTokens <- tokens("user", Some("app"))
        connected  <- client.connect(bankTokens)
        statements <- client.transactions(bankTokens, wanted(ProviderAccountId("acc_1")), now)
        without    <- tokens("user").flatMap(client.connect(_).flip)
      } yield assertTrue(
        connected.accounts.map(
          _.map(account =>
            (account.id.value: String, account.currency: String, account.balanceMinor)
          )
        ) == Some(List(("acc_1", "NZD", Some(1050L)))),
        found.got.forall(received =>
          received.headers.get("authorization").contains("Bearer user") &&
            received.headers.get("x-akahu-id").contains("app")
        ),
        found.got
          .lift(1)
          .map(_.query)
          .contains(
            "start=2026-06-19T23%3A59%3A59.999Z&end=2026-06-30T12%3A00%3A00Z"
          ),
        statements.accountStatements
          .flatMap(_.transactions)
          .map(transaction =>
            (transaction.date.toString, transaction.amount, transaction.merchant)
          ) == List(
          ("2026-06-25", BigDecimal("-3.2"), Some("Countdown")),
          ("2026-06-26", BigDecimal(5), None)
        ),
        without == Failure.TokensRefused
      )
    }
  )

  def spec =
    suite("BankClients")(simpleFin, lunchFlow, monobank, akahu) @@ TestAspect.withLiveClock

}
