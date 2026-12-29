package moneystack.client.akahu

import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{Instant, ZoneId}
import java.util.concurrent.TimeUnit.SECONDS

import scala.util.Try

import zio.*
import zio.http.{Client, Headers}
import zio.json.{jsonField, DeriveJsonDecoder, JsonDecoder}

import moneystack.client.banks.{
  AccountStatement,
  BankClient,
  BankStatements,
  BankTokens,
  ConnectedProvider,
  WantedAccount
}
import moneystack.client.banks.BankClient.Failure
import moneystack.model.budget.*
import moneystack.model.Title
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Loads transactions from Akahu, with the two tokens of a user's personal app: that of the user,
  * and that of the app.
  *
  * @param address
  *   where the service is; only tests use another
  */
final class AkahuClient(httpClient: CommonHttpClient, address: HttpsUrl = AkahuClient.Address)
    extends BankClient {

  import AkahuClient.{*, given}

  val pause: Duration = 1.second

  def connect(bankTokens: BankTokens): IO[Failure, ConnectedProvider] =
    accounts(bankTokens).map(accounts => ConnectedProvider(bankTokens, Some(accounts)))

  def accounts(bankTokens: BankTokens): IO[Failure, List[ProviderAccount]] =
    load[Page[AkahuAccount]](bankTokens, "/accounts").map(
      _.items.filter(_.status == "ACTIVE").flatMap(providerAccount)
    )

  /**
    * One account, for at most 90 days.
    */
  def transactions(
      bankTokens: BankTokens,
      wanted: List[WantedAccount],
      now: Instant
  ): IO[Failure, BankStatements] =
    ZIO
      .foreach(wanted.take(1)) { wantedAccount =>
        val until = Ordering[Instant].min(wantedAccount.from.plus(LongestPeriod), now)
        pages(bankTokens, wantedAccount, until, None, MaxPages).map(found =>
          AccountStatement(wantedAccount.id, found.flatMap(providerTransaction), until)
        )
      }
      .map(BankStatements(_))

  private def pages(
      bankTokens: BankTokens,
      wantedAccount: WantedAccount,
      until: Instant,
      cursor: Option[String],
      pagesLeft: Int
  ): IO[Failure, List[AkahuTransaction]] = {
    val query = (List(
      // The start is not included
      "start" -> wantedAccount.from.minusMillis(1L).toString,
      "end"   -> until.toString
    ) ++ cursor.map("cursor" -> _))
      .map((name, value) => s"$name=${URLEncoder.encode(value, UTF_8)}")
      .mkString("&")
    load[Page[AkahuTransaction]](
      bankTokens,
      s"/accounts/${BankClient.inPath(wantedAccount.id)}/transactions?$query"
    ).flatMap(page =>
      page.cursor.flatMap(_.next) match {
        case None                      => ZIO.succeed(page.items)
        case Some(_) if pagesLeft <= 1 =>
          ZIO.fail(Failure.Malformed("More transactions than expected"))
        case next =>
          pages(bankTokens, wantedAccount, until, next, pagesLeft - 1).map(page.items ++ _)
      }
    )
  }

  private def load[A: JsonDecoder](bankTokens: BankTokens, path: String): IO[Failure, A] =
    ZIO
      .fromOption(bankTokens.appToken)
      .orElseFail(Failure.TokensRefused)
      .flatMap(appToken =>
        BankClient.read[A](
          httpClient.get(
            HttpsUrl.assume(address + path),
            Headers("Authorization" -> s"Bearer ${bankTokens.token}", "X-Akahu-Id" -> appToken)
          )
        )
      )

}

object AkahuClient {

  private val Address: HttpsUrl = HttpsUrl("https://api.akahu.io/v1")
  private val LongestPeriod     = 90.days
  private val MaxPages          = 50
  private val Timeout           = PositiveDuration(30, SECONDS)
  private val MaxBytes          = ByteLimit(2 * 1024 * 1024)
  private val Auckland          = ZoneId.of("Pacific/Auckland")

  /**
    * @param client
    *   from [[CommonHttpClient.verifying]]
    */
  def withLimits(client: Client): AkahuClient =
    AkahuClient(CommonHttpClient(client, Timeout, MaxBytes))

  private final case class Named(name: String)
  private final case class Balance(current: Option[BigDecimal], currency: Option[String])

  private final case class AkahuAccount(
      @jsonField("_id") id: String,
      name: String,
      status: String,
      balance: Balance,
      connection: Option[Named]
  )

  private final case class AkahuTransaction(
      @jsonField("_id") id: String,
      date: String,
      description: Option[String],
      amount: BigDecimal,
      merchant: Option[Named]
  )

  private final case class Cursor(next: Option[String])
  private final case class Page[A](items: List[A], cursor: Option[Cursor])

  private given JsonDecoder[Named]            = DeriveJsonDecoder.gen[Named]
  private given JsonDecoder[Balance]          = DeriveJsonDecoder.gen[Balance]
  private given JsonDecoder[Cursor]           = DeriveJsonDecoder.gen[Cursor]
  private given JsonDecoder[AkahuAccount]     = DeriveJsonDecoder.gen[AkahuAccount]
  private given JsonDecoder[AkahuTransaction] = DeriveJsonDecoder.gen[AkahuTransaction]

  private given accountPage: JsonDecoder[Page[AkahuAccount]] =
    DeriveJsonDecoder.gen[Page[AkahuAccount]]

  private given transactionPage: JsonDecoder[Page[AkahuTransaction]] =
    DeriveJsonDecoder.gen[Page[AkahuTransaction]]

  private def providerAccount(akahuAccount: AkahuAccount) =
    for {
      id           <- ProviderAccountId.option(akahuAccount.id)
      currencyCode <- akahuAccount.balance.currency.flatMap(BankClient.currency)
    } yield ProviderAccount(
      id,
      BankClient.title(akahuAccount.name, Title("Account")),
      akahuAccount.connection.flatMap(connection => BankClient.title(connection.name)),
      currencyCode,
      akahuAccount.balance.current.flatMap(BankClient.minorUnits)
    )

  private def providerTransaction(akahuTransaction: AkahuTransaction) =
    for {
      id <- ProviderTransactionId.option(akahuTransaction.id)
      // Midnight in New Zealand is the day before in UTC
      date <- Try(Instant.parse(akahuTransaction.date).atZone(Auckland).toLocalDate).toOption
    } yield ProviderTransaction(
      id,
      date,
      akahuTransaction.amount,
      akahuTransaction.description.getOrElse(""),
      akahuTransaction.merchant.map(_.name)
    )

}
