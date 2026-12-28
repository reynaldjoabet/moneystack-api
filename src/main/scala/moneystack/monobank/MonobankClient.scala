package moneystack.monobank

import java.time.{Instant, ZoneId}
import java.util.concurrent.TimeUnit.SECONDS
import java.util.Currency

import scala.jdk.CollectionConverters.*
import scala.util.Try

import zio.*
import zio.http.{Client, Headers}
import zio.json.{DeriveJsonDecoder, JsonDecoder}

import moneystack.banks.{BankClient, BankTokens}
import moneystack.banks.BankClient.{AccountStatement, Connected, Failure, Statements, WantedAccount}
import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Loads transactions from Monobank, with the user's personal token. It answers one request in a
  * minute.
  *
  * @param address
  *   where the bank is; only tests use another
  */
final class MonobankClient(
    httpClient: CommonHttpClient,
    address: HttpsUrl = MonobankClient.Address,
    val pause: Duration = 61.seconds
) extends BankClient {

  import MonobankClient.{*, given}

  def connect(bankTokens: BankTokens): IO[Failure, Connected] =
    accounts(bankTokens).map(accounts => Connected(bankTokens, Some(accounts)))

  def accounts(bankTokens: BankTokens): IO[Failure, List[ProviderAccount]] =
    load[ClientInfo](bankTokens, "/personal/client-info").map(_.accounts.flatMap(providerAccount))

  /**
    * One account, for at most 31 days.
    */
  def transactions(
      bankTokens: BankTokens,
      wanted: List[WantedAccount],
      now: Instant
  ): IO[Failure, Statements] =
    ZIO
      .foreach(wanted.take(1)) { wantedAccount =>
        val until = Ordering[Instant].min(wantedAccount.from.plus(LongestPeriod), now)
        pages(bankTokens, wantedAccount, until.getEpochSecond, MaxPages).map(found =>
          AccountStatement(wantedAccount.id, found.flatMap(providerTransaction), until)
        )
      }
      .map(Statements(_))

  /**
    * The newest come first. When there are as many as an answer can have, older ones are missing.
    */
  private def pages(
      bankTokens: BankTokens,
      wantedAccount: WantedAccount,
      until: Long,
      left: Int
  ): IO[Failure, List[MonoTransaction]] = {
    val from = wantedAccount.from.getEpochSecond
    load[List[MonoTransaction]](
      bankTokens,
      s"/personal/statement/${BankClient.inPath(wantedAccount.id)}/$from/$until"
    ).flatMap { page =>
      val oldest = page.map(_.time).minOption.getOrElse(from)
      if (page.sizeIs < PageSize || oldest <= from) ZIO.succeed(page)
      else if (left <= 1 || oldest >= until)
        ZIO.fail(Failure.Malformed("More transactions than expected"))
      else
        pages(bankTokens, wantedAccount, oldest, left - 1).delay(pause).map(page ++ _)
    }
  }

  private def load[A: JsonDecoder](bankTokens: BankTokens, path: String): IO[Failure, A] =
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

  private val Timeout  = PositiveDuration(30, SECONDS)
  private val MaxBytes = ByteLimit(2 * 1024 * 1024)
  private val Kyiv     = ZoneId.of("Europe/Kyiv")

  /**
    * @param client
    *   from [[CommonHttpClient.verifying]]
    */
  def withLimits(client: Client): MonobankClient =
    MonobankClient(CommonHttpClient(client, Timeout, MaxBytes))

  private final case class MonoAccount(
      id: String,
      balance: Long,
      currencyCode: Int,
      `type`: Option[String],
      maskedPan: Option[List[String]],
      iban: Option[String]
  )

  private final case class ClientInfo(accounts: List[MonoAccount])

  // Its amounts are in minor units
  private final case class MonoTransaction(
      id: String,
      time: Long,
      description: Option[String],
      amount: Long,
      comment: Option[String]
  )

  private given JsonDecoder[MonoAccount]     = DeriveJsonDecoder.gen[MonoAccount]
  private given JsonDecoder[ClientInfo]      = DeriveJsonDecoder.gen[ClientInfo]
  private given JsonDecoder[MonoTransaction] = DeriveJsonDecoder.gen[MonoTransaction]

  // The numbers of ISO 4217. Old currencies share some of them
  private val currencies: Map[Int, CurrencyCode] =
    Currency.getAvailableCurrencies.asScala.toList
      .groupMap(_.getNumericCode)(_.getCurrencyCode)
      .collect { case (number, List(code)) => CurrencyCode.option(code).map(number -> _) }
      .flatten
      .toMap ++ Map(
      980 -> CurrencyCode("UAH"),
      840 -> CurrencyCode.USD,
      978 -> CurrencyCode.EUR,
      826 -> CurrencyCode.GBP,
      985 -> CurrencyCode("PLN")
    )

  private def providerAccount(account: MonoAccount) =
    for {
      id           <- ProviderAccountId.option(account.id)
      currencyCode <- currencies.get(account.currencyCode)
      card          = account.maskedPan.flatMap(_.headOption).map(number => s" ${number.takeRight(4)}")
      kind          = account.`type`.fold("Account")(_.capitalize)
    } yield ProviderAccount(
      id,
      BankClient.title(kind + card.getOrElse(""), Title("Account")),
      Some(Title("Monobank")),
      currencyCode,
      Some(account.balance)
    )

  /**
    * Also those that the bank only holds: they keep their id, and shops take days to collect.
    */
  private def providerTransaction(transaction: MonoTransaction) =
    for {
      id   <- ProviderTransactionId.option(transaction.id)
      date <- Try(Instant.ofEpochSecond(transaction.time).atZone(Kyiv).toLocalDate).toOption
    } yield ProviderTransaction(
      id,
      date,
      BigDecimal(transaction.amount) / 100,
      transaction.description.getOrElse(""),
      None,
      transaction.comment
    )

}
