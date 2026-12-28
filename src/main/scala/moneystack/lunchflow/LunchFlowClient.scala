package moneystack.lunchflow

import java.time.{Instant, LocalDate, ZoneOffset}
import java.util.concurrent.TimeUnit.SECONDS

import scala.util.Try

import zio.*
import zio.http.{Client, Headers}
import zio.json.{jsonField, DeriveJsonDecoder, JsonDecoder}

import moneystack.banks.{BankClient, BankTokens}
import moneystack.banks.BankClient.{AccountStatement, Connected, Failure, Statements, WantedAccount}
import moneystack.model.budget.*
import moneystack.model.text.Title
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Loads transactions from Lunch Flow, with the user's API key.
  *
  * @param address
  *   where the service is; only tests use another
  */
final class LunchFlowClient(
    httpClient: CommonHttpClient,
    address: HttpsUrl = LunchFlowClient.Address
) extends BankClient {

  import LunchFlowClient.{*, given}

  val pause: Duration = 1.second

  def connect(bankTokens: BankTokens): IO[Failure, Connected] =
    accounts(bankTokens).map(accounts => Connected(bankTokens, Some(accounts)))

  def accounts(bankTokens: BankTokens): IO[Failure, List[ProviderAccount]] =
    load[Accounts](bankTokens, "/accounts").map(_.accounts.flatMap(providerAccount))

  /**
    * One account. The answer always has everything that Lunch Flow knows of it.
    */
  def transactions(
      bankTokens: BankTokens,
      wanted: List[WantedAccount],
      now: Instant
  ): IO[Failure, Statements] =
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
      .map(Statements(_))

  private def load[A: JsonDecoder](bankTokens: BankTokens, path: String): IO[Failure, A] =
    BankClient.read[A](
      httpClient.get(HttpsUrl.assume(address + path), Headers("x-api-key" -> bankTokens.token))
    )

}

object LunchFlowClient {

  private val Address: HttpsUrl = HttpsUrl("https://lunchflow.app/api/v1")
  private val Timeout           = PositiveDuration(30, SECONDS)
  private val MaxBytes          = ByteLimit(10 * 1024 * 1024)

  /**
    * @param client
    *   from [[CommonHttpClient.verifying]]
    */
  def withLimits(client: Client): LunchFlowClient =
    LunchFlowClient(CommonHttpClient(client, Timeout, MaxBytes))

  private final case class FlowAccount(
      id: Long,
      name: String,
      @jsonField("institution_name") institutionName: Option[String],
      currency: Option[String]
  )

  private final case class FlowTransaction(
      id: Option[String],
      amount: BigDecimal,
      date: String,
      merchant: Option[String],
      description: Option[String],
      isPending: Option[Boolean]
  )

  private final case class Accounts(accounts: List[FlowAccount])
  private final case class Transactions(transactions: List[FlowTransaction])

  private given JsonDecoder[FlowAccount]     = DeriveJsonDecoder.gen[FlowAccount]
  private given JsonDecoder[FlowTransaction] = DeriveJsonDecoder.gen[FlowTransaction]
  private given JsonDecoder[Accounts]        = DeriveJsonDecoder.gen[Accounts]
  private given JsonDecoder[Transactions]    = DeriveJsonDecoder.gen[Transactions]

  private def providerAccount(account: FlowAccount) =
    for {
      id           <- ProviderAccountId.option(account.id.toString)
      currencyCode <- account.currency.flatMap(BankClient.currency)
    } yield ProviderAccount(
      id,
      BankClient.title(account.name, Title("Account")),
      account.institutionName.flatMap(BankClient.title(_)),
      currencyCode,
      None
    )

  /**
    * None while it is pending. It has no id then.
    */
  private def providerTransaction(transaction: FlowTransaction) =
    for {
      id <- transaction.id.flatMap(ProviderTransactionId.option)
      if !transaction.isPending.contains(true)
      // Some have a time after the day
      date <- Try(LocalDate.parse(transaction.date.take(10))).toOption
    } yield ProviderTransaction(
      id,
      date,
      transaction.amount,
      transaction.description.getOrElse(""),
      transaction.merchant
    )

}
