package moneystack.banks

import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant

import zio.*
import zio.json.JsonDecoder

import moneystack.model.budget.{ProviderAccount, ProviderAccountId, ProviderTransaction}
import moneystack.model.money.{CurrencyCode, DecimalText}
import moneystack.model.text.Title
import resourceserver.infra.CommonHttpClient
import resourceserver.model.JsonReader

/**
  * Asks one provider for the accounts and transactions of a user's banks.
  */
trait BankClient {

  /**
    * Finds out whether the tokens are right.
    */
  def connect(bankTokens: BankTokens): IO[BankClient.Failure, BankClient.Connected]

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
      wanted: List[BankClient.WantedAccount],
      now: Instant
  ): IO[BankClient.Failure, BankClient.Statements]

  /**
    * How long to wait between two requests with the same tokens.
    */
  def pause: Duration

}

object BankClient {

  /**
    * @param bankTokens
    *   those to use from now on, which can differ from what the user has
    * @param accounts
    *   None when they still have to be asked for
    */
  final case class Connected(bankTokens: BankTokens, accounts: Option[List[ProviderAccount]])

  final case class WantedAccount(id: ProviderAccountId, from: Instant)

  /**
    * @param until
    *   everything before that is in `transactions`
    */
  final case class AccountStatement(
      id: ProviderAccountId,
      transactions: List[ProviderTransaction],
      until: Instant
  ) derives CanEqual

  /**
    * @param failedAccountIds
    *   those that were asked for and could not be loaded
    * @param bankLoginNeeded
    *   one of the banks wants the user to log in again
    * @param detail
    *   what the provider says to the user
    */
  final case class Statements(
      accountStatements: List[AccountStatement],
      failedAccountIds: List[ProviderAccountId] = Nil,
      bankLoginNeeded: Boolean = false,
      detail: Option[String] = None
  )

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
    case Unreachable(cause: CommonHttpClient.Failure)
    case Refused(status: Int)

    /**
      * Not the answer that we know.
      */
    case Malformed(problem: String)

  }

  /**
    * The document of an answer with the status 200.
    */
  def read[A: JsonDecoder](
      answer: IO[CommonHttpClient.Failure, CommonHttpClient.Answer]
  ): IO[Failure, A] =
    answer
      .mapError(Failure.Unreachable(_))
      .flatMap(found =>
        ZIO.fromEither(found.status match {
          case 200 =>
            JsonReader.read[A](found.body.toArray).left.map(Failure.Malformed(_))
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
