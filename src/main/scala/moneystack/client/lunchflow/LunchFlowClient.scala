package moneystack.client.lunchflow

import java.time.{Instant, LocalDate, ZoneOffset}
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
import resourceserver.infra.HttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, NonNegativeDuration}

/**
  * Loads transactions from Lunch Flow, with the user's API key.
  *
  * @param address
  *   where the service is; only tests use another
  */
final class LunchFlowClient(
    httpClient: HttpClient,
    address: HttpsUrl = LunchFlowClient.Address
) extends BankClient {

  import LunchFlowClient.{*, given}

  val pause: Duration = BankProvider.LunchFlow.pause

  def connect(bankTokens: BankTokens): IO[Failure, ConnectedProvider] =
    accounts(bankTokens).map(accounts => ConnectedProvider(bankTokens, Some(accounts)))

  def accounts(bankTokens: BankTokens): IO[Failure, List[ProviderAccount]] =
    load[Accounts](bankTokens, "/accounts").map(_.accounts.flatMap(providerAccount))

  /**
    * One account. The answer always has everything that Lunch Flow knows of it.
    */
  def transactions(
      bankTokens: BankTokens,
      wanted: List[WantedAccount],
      now: Instant
  ): IO[Failure, BankStatements] =
    ZIO
      .foreach(wanted.take(1))(wantedAccount =>
        load[Transactions](
          bankTokens,
          s"/accounts/${BankClient.inPath(wantedAccount.id)}/transactions?include_pending=false"
        ).map(found =>
          AccountStatement(
            wantedAccount.id,
            found.transactions
              .flatMap(providerTransaction)
              .filterNot(_.date.isBefore(wantedAccount.from.atZone(ZoneOffset.UTC).toLocalDate)),
            now
          )
        )
      )
      .map(BankStatements(_))

  private def load[A: JsonDecoder](bankTokens: BankTokens, path: String): IO[Failure, A] =
    BankClient.read[A](
      httpClient.get(HttpsUrl.assume(address + path), Headers("x-api-key" -> bankTokens.token))
    )

}

object LunchFlowClient {

  private val Address: HttpsUrl = HttpsUrl("https://lunchflow.app/api/v1")
  private val Timeout           = NonNegativeDuration(30, SECONDS)
  private val MaxBytes          = ByteLimit(10 * 1024 * 1024)

  /**
    * @param client
    *   from [[HttpClient.verifying]]
    */
  def withLimits(client: Client): LunchFlowClient =
    LunchFlowClient(HttpClient(client, Timeout, MaxBytes))

  private final case class LunchFlowAccount(
      id: Long,
      name: String,
      @jsonField("institution_name") institutionName: Option[String],
      currency: Option[String]
  )

  private final case class LunchFlowTransaction(
      id: Option[String],
      amount: BigDecimal,
      date: String,
      merchant: Option[String],
      description: Option[String],
      isPending: Option[Boolean]
  )

  private final case class Accounts(accounts: List[LunchFlowAccount])
  private final case class Transactions(transactions: List[LunchFlowTransaction])

  private given JsonDecoder[LunchFlowAccount]     = DeriveJsonDecoder.gen[LunchFlowAccount]
  private given JsonDecoder[LunchFlowTransaction] = DeriveJsonDecoder.gen[LunchFlowTransaction]
  private given JsonDecoder[Accounts]             = DeriveJsonDecoder.gen[Accounts]
  private given JsonDecoder[Transactions]         = DeriveJsonDecoder.gen[Transactions]

  private def providerAccount(lunchFlowAccount: LunchFlowAccount) =
    for {
      id           <- ProviderAccountId.option(lunchFlowAccount.id.toString)
      currencyCode <- lunchFlowAccount.currency.flatMap(BankClient.currency)
    } yield ProviderAccount(
      id,
      BankClient.title(lunchFlowAccount.name, Title("Account")),
      lunchFlowAccount.institutionName.flatMap(BankClient.title(_)),
      currencyCode,
      None
    )

  /**
    * None while it is pending. It has no id then.
    */
  private def providerTransaction(lunchFlowTransaction: LunchFlowTransaction) =
    for {
      id <- lunchFlowTransaction.id.flatMap(ProviderTransactionId.option)
      if !lunchFlowTransaction.isPending.contains(true)
      // Some have a time after the day
      date <- Try(LocalDate.parse(lunchFlowTransaction.date.take(10))).toOption
    } yield ProviderTransaction(
      id,
      date,
      lunchFlowTransaction.amount,
      lunchFlowTransaction.description.getOrElse(""),
      lunchFlowTransaction.merchant
    )

}
