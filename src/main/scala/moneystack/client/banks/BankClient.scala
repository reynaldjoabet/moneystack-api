package moneystack.client.banks

import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant

import zio.*

import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import moneystack.model.budget.{ProviderAccount, ProviderAccountId}
import moneystack.model.money.{CurrencyCode, DecimalText}
import moneystack.model.JsonCodecs
import moneystack.model.Title
import resourceserver.infra.HttpClient

/**
  * Asks one provider for the accounts and transactions of a user's banks.
  */
trait BankClient {

  /**
    * Finds out whether the tokens are right.
    */
  def connect(bankTokens: BankTokens): IO[BankClient.Failure, ConnectedProvider]

  def accounts(bankTokens: BankTokens): IO[BankClient.Failure, List[ProviderAccount]]

  /**
    * One part of what was asked for: as many accounts and as long a time as the provider answers at
    * once. The rest is asked for after [[pause]].
    *
    * @param wanted
    *   not empty: the accounts, and from when on. The one that goes back furthest is first, and is
    *   always in the part
    */
  def transactions(
      bankTokens: BankTokens,
      wanted: List[WantedAccount],
      now: Instant
  ): IO[BankClient.Failure, BankStatements]

  /**
    * How long to wait between two requests with the same tokens.
    */
  def pause: Duration

  /**
    * Whether [[transactions]] asks for only the first wanted account in each request. Multi-account
    * providers (like SimpleFIN) report per-account failures in [[BankStatements.failedAccountIds]]
    * instead.
    */
  def oneAccountPerRequest: Boolean = true

}

object BankClient {

  enum Failure derives CanEqual {

    /**
      * The provider doesn't take the tokens.
      */
    case TokensRefused

    /**
      * @param retryAfter
      *   how long the provider asks us to wait
      */
    case TooManyRequests(retryAfter: Option[Duration])
    case Unreachable(cause: HttpClient.Failure)
    case Refused(status: Int)

    /**
      * Not the answer that we know.
      */
    case Malformed(problem: String)

  }

  /**
    * The document of an answer with the status 200.
    */
  def read[A: JsonValueCodec](
      answer: IO[HttpClient.Failure, HttpClient.HttpResponse]
  ): IO[Failure, A] =
    answer
      .mapError(Failure.Unreachable(_))
      .flatMap(found =>
        ZIO.fromEither(found.status match {
          case 200 =>
            JsonCodecs.provider[A](found.body.toArray).left.map(Failure.Malformed(_))
          case status => Left(refusal(status, found.retryAfter))
        })
      )

  def refusal(status: Int, retryAfter: Option[Duration]): Failure = status match {
    case 401 | 403 => Failure.TokensRefused
    case 429       => Failure.TooManyRequests(retryAfter)
    case _         => Failure.Refused(status)
  }

  // Everything a provider sends can be wrong, too long, or made to look like something else

  private val Unwanted = """[\s\p{Cntrl}\p{Cf}\p{Cs}]+""".r

  def cleaned(text: String): String = Unwanted.replaceAllIn(text, " ").trim

  def title(text: String): Option[Title] = Title.option(cleaned(text).take(200).trim)

  def title(text: String, otherwise: Title): Title = title(text).getOrElse(otherwise)

  /**
    * An id as a part of the path of an address.
    */
  def inPath(id: ProviderAccountId): String = URLEncoder.encode(id.value, UTF_8).replace("+", "%20")

  /**
    * None for what is no currency, such as the points of an airline.
    */
  def currency(text: String): Option[CurrencyCode] = CurrencyCode.option(text.toUpperCase)

  def minorUnits(amount: BigDecimal): Option[Long] =
    DecimalText
      .inRange(amount)
      .map(number => (number * 100).setScale(0, BigDecimal.RoundingMode.HALF_EVEN))
      .filter(_.isValidLong)
      .map(_.toLong)

}
