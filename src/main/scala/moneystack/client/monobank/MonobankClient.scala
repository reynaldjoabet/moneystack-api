package moneystack.client.monobank

import java.time.{Instant, ZoneId}
import java.util.concurrent.TimeUnit.SECONDS
import java.util.Currency

import scala.jdk.CollectionConverters.*
import scala.util.Try

import zio.*
import zio.http.{Client, Headers}

import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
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
import moneystack.model.money.CurrencyCode
import moneystack.model.JsonCodecs
import moneystack.model.Title
import resourceserver.infra.HttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, NonNegativeDuration}

/**
  * Loads transactions from Monobank, with the user's personal token. It answers one request in a
  * minute.
  *
  * @param address
  *   where the bank is; only tests use another
  */
final class MonobankClient(
    httpClient: HttpClient,
    address: HttpsUrl = MonobankClient.Address,
    val pause: Duration = BankProvider.Monobank.pause
) extends BankClient {

  import MonobankClient.{*, given}

  def connect(bankTokens: BankTokens): IO[Failure, ConnectedProvider] =
    accounts(bankTokens).map(accounts => ConnectedProvider(bankTokens, Some(accounts)))

  def accounts(bankTokens: BankTokens): IO[Failure, List[ProviderAccount]] =
    load[ClientInfo](bankTokens, "/personal/client-info").map(_.accounts.flatMap(providerAccount))

  /**
    * One account, for at most 31 days.
    */
  def transactions(
      bankTokens: BankTokens,
      wanted: List[WantedAccount],
      now: Instant
  ): IO[Failure, BankStatements] =
    ZIO
      .foreach(wanted.take(1)) { wantedAccount =>
        val until = Ordering[Instant].min(wantedAccount.from.plus(LongestPeriod), now)
        pages(bankTokens, wantedAccount, until.getEpochSecond, MaxPages).map(found =>
          AccountStatement(wantedAccount.id, found.flatMap(providerTransaction), until)
        )
      }
      .map(BankStatements(_))

  /**
    * The newest come first. When there are as many as an answer can have, older ones are missing.
    */
  private def pages(
      bankTokens: BankTokens,
      wantedAccount: WantedAccount,
      until: Long,
      pagesLeft: Int
  ): IO[Failure, List[MonobankTransaction]] = {
    val from = wantedAccount.from.getEpochSecond
    load[List[MonobankTransaction]](
      bankTokens,
      s"/personal/statement/${BankClient.inPath(wantedAccount.id)}/$from/$until"
    ).flatMap { page =>
      val oldest = page.map(_.time).minOption.getOrElse(from)
      if (page.sizeIs < PageSize || oldest <= from) ZIO.succeed(page)
      else if (pagesLeft <= 1 || oldest >= until)
        ZIO.fail(Failure.Malformed("More transactions than expected"))
      else
        pages(bankTokens, wantedAccount, oldest, pagesLeft - 1).delay(pause).map(page ++ _)
    }
  }

  private def load[A: JsonValueCodec](bankTokens: BankTokens, path: String): IO[Failure, A] =
    BankClient.read[A](
      httpClient.get(HttpsUrl.assume(address + path), Headers("X-Token" -> bankTokens.token))
    )

}

object MonobankClient {

  private val Address: HttpsUrl = HttpsUrl("https://api.monobank.ua")
  private val LongestPeriod     = 31.days
  private val PageSize          = 500

  // With the pauses less time than a connection is reserved for
  private val MaxPages = 8

  private val Timeout  = NonNegativeDuration(30, SECONDS)
  private val MaxBytes = ByteLimit(2 * 1024 * 1024)
  private val Kyiv     = ZoneId.of("Europe/Kyiv")

  /**
    * @param client
    *   from [[HttpClient.verifying]]
    */
  def withLimits(client: Client): MonobankClient =
    MonobankClient(HttpClient(client, Timeout, MaxBytes))

  private final case class MonobankAccount(
      id: String,
      balance: Long,
      currencyCode: Int,
      `type`: Option[String],
      maskedPan: Option[List[String]],
      iban: Option[String]
  )

  private final case class ClientInfo(accounts: List[MonobankAccount])

  // Its amounts are in minor units
  private final case class MonobankTransaction(
      id: String,
      time: Long,
      description: Option[String],
      amount: Long,
      comment: Option[String]
  )

  private given clientInfoDecoder: JsonValueCodec[ClientInfo] = JsonCodecs.decoder[ClientInfo]

  private given transactionsDecoder: JsonValueCodec[List[MonobankTransaction]] =
    JsonCodecs.decoder[List[MonobankTransaction]]

  // The numbers of ISO 4217. Without those that an old and a new currency share
  private val currencyCodes: Map[Int, CurrencyCode] =
    Currency.getAvailableCurrencies.asScala.toList
      .groupMap(_.getNumericCode)(_.getCurrencyCode)
      .collect { case (number, List(code)) => CurrencyCode.option(code).map(number -> _) }
      .flatten
      .toMap

  private def providerAccount(monobankAccount: MonobankAccount) =
    for {
      id           <- ProviderAccountId.option(monobankAccount.id)
      currencyCode <- currencyCodes.get(monobankAccount.currencyCode)
      card          =
        monobankAccount.maskedPan.flatMap(_.headOption).map(number => s" ${number.takeRight(4)}")
      accountType = monobankAccount.`type`.fold("Account")(_.capitalize)
    } yield ProviderAccount(
      id,
      BankClient.title(accountType + card.getOrElse(""), Title("Account")),
      Some(Title("Monobank")),
      currencyCode,
      Some(monobankAccount.balance)
    )

  /**
    * Also those that the bank only holds: they keep their id, and shops take days to collect.
    */
  private def providerTransaction(monobankTransaction: MonobankTransaction) =
    for {
      id   <- ProviderTransactionId.option(monobankTransaction.id)
      date <- Try(Instant.ofEpochSecond(monobankTransaction.time).atZone(Kyiv).toLocalDate).toOption
    } yield ProviderTransaction(
      id,
      date,
      BigDecimal(monobankTransaction.amount) / 100,
      monobankTransaction.description.getOrElse(""),
      None,
      monobankTransaction.comment
    )

}
