package moneystack.simplefin

import java.net.{URI, URLEncoder}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{Instant, ZoneOffset}
import java.util.concurrent.TimeUnit.SECONDS
import java.util.Base64

import scala.util.Try

import zio.*
import zio.http.{Body, Client, Headers}
import zio.json.{jsonField, DeriveJsonDecoder, JsonDecoder}

import moneystack.banks.{BankClient, BankTokens}
import moneystack.banks.BankClient.{AccountStatement, Connected, Failure, Statements, WantedAccount}
import moneystack.model.budget.*
import moneystack.model.money.DecimalText
import moneystack.model.text.Title
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Loads transactions from a SimpleFIN server (https://www.simplefin.org/protocol.html, version 2).
  *
  * The user brings a token, which is the address where we get, once, the real address and password.
  * So users choose which server we call: `httpClient` has to refuse addresses inside our network.
  */
final class SimpleFinClient(httpClient: CommonHttpClient) extends BankClient {

  import SimpleFinClient.{*, given}

  // About 24 requests a day are fine, and the first time needs 5
  val pause: Duration = 2.seconds

  /**
    * The token is used up afterwards, so the accounts are not asked for here: what we got would be
    * lost if that failed.
    */
  def connect(bankTokens: BankTokens): IO[Failure, Connected] =
    for {
      claimUrl <- ZIO.fromOption(claimUrl(bankTokens.token)).orElseFail(Failure.TokensRefused)
      answer   <- httpClient.post(claimUrl, Body.empty).mapError(Failure.Unreachable(_))
      _        <- ZIO
             .fail(BankClient.refusal(answer.status, answer.retryAfter))
             .unless(answer.status == 200)
      accessTokens <- ZIO
                        .fromOption(
                          BankTokens
                            .either(String(answer.body.toArray, UTF_8).trim, None)
                            .toOption
                            .filter(tokens => AccessUrl.of(tokens.token).isDefined)
                        )
                        .orElseFail(Failure.Malformed("No address with a password"))
    } yield Connected(accessTokens, None)

  def accounts(bankTokens: BankTokens): IO[Failure, List[ProviderAccount]] =
    load(bankTokens, List("balances-only" -> "1")).map(accountSet =>
      accountSet.accounts.flatMap(providerAccount(accountSet, _))
    )

  /**
    * All accounts at once, for at most 44 days.
    */
  def transactions(
      bankTokens: BankTokens,
      wanted: List[WantedAccount],
      now: Instant
  ): IO[Failure, Statements] = {
    val from  = wanted.map(_.from).min
    val until = Ordering[Instant].min(from.plus(LongestPeriod), now)
    load(
      bankTokens,
      List(
        "start-date" -> from.getEpochSecond.toString,
        // The end is not included
        "end-date" -> (until.getEpochSecond + 1L).toString
      ) ++ wanted.map(wantedAccount => "account" -> wantedAccount.id.value)
    ).map { accountSet =>
      val incomplete = accountSet.errors.filter(_.code.startsWith("act.")).flatMap(_.accountId)
      // Of a bank that wants a login we would only get what is old
      val withoutLogin =
        accountSet.errors.filter(_.code.startsWith("con.")).flatMap(_.connectionId)
      Statements(
        for {
          wantedAccount <- wanted.filter(_.from.isBefore(until))
          account       <- accountSet.accounts.find(_.id == wantedAccount.id.value)
          if !incomplete.contains(account.id) &&
            !account.connectionId.exists(withoutLogin.contains)
        } yield AccountStatement(
          wantedAccount.id,
          account.transactions.getOrElse(Nil).flatMap(providerTransaction),
          until
        ),
        accountSet.errors.exists(_.code == "con.auth"),
        accountSet.errors.headOption.map(problem => BankClient.cleaned(problem.message).take(500))
      )
    }
  }

  private def load(
      bankTokens: BankTokens,
      parameters: List[(String, String)]
  ): IO[Failure, AccountSet] =
    for {
      accessUrl <- ZIO.fromOption(AccessUrl.of(bankTokens.token)).orElseFail(Failure.TokensRefused)
      query      = (("version" -> "2") :: parameters)
                .map((name, value) => s"$name=${URLEncoder.encode(value, UTF_8)}")
                .mkString("&")
      accountSet <- BankClient.read[AccountSet](
                      httpClient.get(
                        HttpsUrl.assume(s"${accessUrl.address}/accounts?$query"),
                        Headers("Authorization" -> accessUrl.authorization)
                      )
                    )
      _ <- ZIO.fail(Failure.TokensRefused).when(accountSet.errors.exists(_.code == "gen.auth"))
    } yield accountSet

}

object SimpleFinClient {

  // The server recommends at most 45 days
  private val LongestPeriod = 44.days

  // It may ask the banks first
  private val Timeout  = PositiveDuration(120, SECONDS)
  private val MaxBytes = ByteLimit(10 * 1024 * 1024)

  /**
    * @param client
    *   from [[CommonHttpClient.verifying]] with `OutgoingAddresses.PublicOnly`
    */
  def withLimits(client: Client): SimpleFinClient =
    SimpleFinClient(CommonHttpClient(client, Timeout, MaxBytes))

  /**
    * The user name and the password, which must not be in an address that we call: addresses end up
    * in logs.
    */
  private final class AccessUrl(val address: HttpsUrl, val authorization: String)

  private object AccessUrl {

    def of(text: String): Option[AccessUrl] =
      for {
        uri      <- Try(URI(text)).toOption
        userInfo <- Option(uri.getUserInfo)
        if userInfo.contains(":") && Option(uri.getRawQuery).isEmpty
        address <- withoutUser(uri)
      } yield AccessUrl(
        HttpsUrl.assume(address.stripSuffix("/")),
        s"Basic ${Base64.getEncoder.encodeToString(userInfo.getBytes(UTF_8))}"
      )

  }

  private def withoutUser(uri: URI): Option[HttpsUrl] =
    Option(uri.getHost)
      .map { host =>
        val port = if (uri.getPort == -1) "" else s":${uri.getPort}"
        s"${uri.getScheme}://$host$port${Option(uri.getRawPath).getOrElse("")}"
      }
      .flatMap(HttpsUrl.option)

  private def claimUrl(token: String): Option[HttpsUrl] =
    Try(String(Base64.getDecoder.decode(token), UTF_8).trim).toOption
      .flatMap(HttpsUrl.option)
      .filter(url => Try(URI(url)).toOption.exists(uri => Option(uri.getRawUserInfo).isEmpty))

  private final case class Problem(
      code: String,
      @jsonField("msg") message: String,
      @jsonField("conn_id") connectionId: Option[String],
      @jsonField("account_id") accountId: Option[String]
  )

  private final case class Connection(@jsonField("conn_id") id: String, name: String)

  private final case class FinTransaction(
      id: String,
      posted: Long,
      amount: String,
      description: Option[String],
      // Not in the protocol, but the SimpleFIN Bridge has it
      payee: Option[String],
      @jsonField("transacted_at") transactedAt: Option[Long],
      pending: Option[Boolean]
  )

  private final case class FinAccount(
      id: String,
      name: String,
      @jsonField("conn_id") connectionId: Option[String],
      currency: String,
      balance: String,
      transactions: Option[List[FinTransaction]]
  )

  private final case class AccountSet(
      errlist: Option[List[Problem]],
      connections: Option[List[Connection]],
      accounts: List[FinAccount]
  ) {
    def errors: List[Problem] = errlist.getOrElse(Nil)
  }

  private given JsonDecoder[Problem]        = DeriveJsonDecoder.gen[Problem]
  private given JsonDecoder[Connection]     = DeriveJsonDecoder.gen[Connection]
  private given JsonDecoder[FinTransaction] = DeriveJsonDecoder.gen[FinTransaction]
  private given JsonDecoder[FinAccount]     = DeriveJsonDecoder.gen[FinAccount]
  private given JsonDecoder[AccountSet]     = DeriveJsonDecoder.gen[AccountSet]

  /**
    * None for an account in something that is no currency, which SimpleFIN allows.
    */
  private def providerAccount(accountSet: AccountSet, account: FinAccount) =
    for {
      id           <- ProviderAccountId.option(account.id)
      currencyCode <- BankClient.currency(account.currency)
    } yield ProviderAccount(
      id,
      BankClient.title(account.name, Title("Account")),
      accountSet.connections
        .getOrElse(Nil)
        .find(connection => account.connectionId.contains(connection.id))
        .flatMap(connection => BankClient.title(connection.name)),
      currencyCode,
      DecimalText.parse(account.balance).flatMap(BankClient.minorUnits)
    )

  /**
    * None while it is pending: its amount can still change. It has a day, and no time of day that
    * would say in which time zone.
    */
  private def providerTransaction(transaction: FinTransaction) =
    for {
      id     <- ProviderTransactionId.option(transaction.id)
      amount <- DecimalText.parse(transaction.amount)
      if transaction.posted != 0L && !transaction.pending.contains(true)
      // When it was bought is what the user remembers
      at    = transaction.transactedAt.filter(_ > 0L).getOrElse(transaction.posted)
      date <- Try(Instant.ofEpochSecond(at).atZone(ZoneOffset.UTC).toLocalDate).toOption
    } yield ProviderTransaction(
      id,
      date,
      amount,
      transaction.description.getOrElse(""),
      transaction.payee
    )

}
