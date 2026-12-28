package moneystack.prices

import java.time.LocalDate

import zio.*

import moneystack.model.portfolio.PortfolioApi.ClosePrice
import moneystack.model.portfolio.PriceRequest
import resourceserver.infra.CommonHttpClient

/**
  * Loads the prices that one provider publishes.
  */
trait PriceClient {

  /**
    * The prices as they were on each day until now, in the currency of the request and with one
    * price for a day. They are not adjusted for later splits, because the portfolio counts the
    * shares that somebody had on that day.
    */
  def prices(priceRequest: PriceRequest): IO[PriceClient.Failure, List[ClosePrice]]

  /**
    * How long to wait between two requests, so that the provider doesn't refuse them.
    */
  def pause: Duration

}

object PriceClient {

  enum Failure derives CanEqual {

    case UnknownSymbol
    case OtherCurrency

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
    * What an answer other than 200 means to every provider.
    */
  def refusal(answer: CommonHttpClient.Answer): Failure = answer.status match {
    case 404    => Failure.UnknownSymbol
    case 429    => Failure.TooManyRequests(answer.retryAfter)
    case status => Failure.Refused(status)
  }

  /**
    * One price for each day, the last one if there are several, without days before `from` and
    * prices that can't be right.
    */
  def onePerDay(from: LocalDate, closePrices: List[ClosePrice]): List[ClosePrice] =
    closePrices
      .filter(closePrice => !closePrice.date.isBefore(from) && closePrice.close > 0)
      .map(closePrice => closePrice.date -> closePrice)
      .toMap
      .values
      .toList
      .sortBy(_.date)

}
