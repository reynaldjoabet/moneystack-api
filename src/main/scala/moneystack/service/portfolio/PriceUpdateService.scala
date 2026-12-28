package moneystack.service.portfolio

import zio.*

import moneystack.model.portfolio.*
import moneystack.prices.PriceClient
import moneystack.prices.PriceClient.Failure
import moneystack.repository.portfolio.PriceSourceRepository
import resourceserver.infra.LogContext

/**
  * Loads the prices of all assets that have a price source. A symbol that several assets have is
  * asked for once. Doing it again changes nothing, unless a price was corrected.
  *
  * @param priceClients
  *   a provider that is missing is switched off
  */
final class PriceUpdateService(
    priceSourceRepository: PriceSourceRepository,
    priceClients: Map[PriceProvider, PriceClient]
) {

  import PriceUpdateService.*

  /**
    * One provider doesn't wait for the other. Fails when a provider answered nothing at all, after
    * the others have finished: then somebody has to look at it. That one symbol is wrong is only
    * written to its source, for the user who chose it.
    *
    * @return
    *   how many prices were added or corrected
    */
  val update: IO[ProviderFailed, Int] =
    for {
      priceRequests <- priceSourceRepository.requests(OverlapDays, MaxRequests)
      results       <- ZIO.foreachPar(priceClients.toList)((priceProvider, priceClient) =>
                   updateFrom(
                     priceProvider,
                     priceClient,
                     priceRequests.filter(_.provider == priceProvider)
                   ).either
                 )
      changed = results.collect { case Right(count) => count }.sum
      _      <- ZIO.logInfo("The prices are up to date") @@
             LogContext.details("symbols" -> priceRequests.size, "changed" -> changed)
      _ <- ZIO.foreachDiscard(results.collectFirst { case Left(failure) => failure })(ZIO.fail(_))
    } yield changed

  private def updateFrom(
      priceProvider: PriceProvider,
      priceClient: PriceClient,
      priceRequests: List[PriceRequest]
  ): IO[ProviderFailed, Int] =
    for {
      results <- ZIO.foreach(priceRequests)(priceRequest =>
                   load(priceClient, priceRequest) <* ZIO.sleep(priceClient.pause)
                 )
      answered = results.count(!_.left.exists(isOfProvider))
      _       <- ZIO
             .fail(ProviderFailed(priceProvider))
             .when(priceRequests.nonEmpty && answered == 0)
    } yield results.collect { case Right(count) => count }.sum

  private def load(
      priceClient: PriceClient,
      priceRequest: PriceRequest
  ): UIO[Either[Failure, Int]] =
    priceClient
      .prices(priceRequest)
      .retry(patient)
      .either
      .flatMap(result =>
        Clock.instant.flatMap(now =>
          result match {
            case Right(closePrices) =>
              priceSourceRepository.store(priceRequest, closePrices, OverlapDays, now).asRight
            case Left(failure) =>
              // The symbol is what a user typed, so it is not in the log of a mistake of theirs
              ZIO.logWarning("Prices not loaded") @@ LogContext.details(
                "provider" -> priceRequest.provider.key,
                "problem"  -> problemOf(failure).key,
                "failure"  -> failure
              ) *> priceSourceRepository
                .recordProblem(priceRequest, problemOf(failure), now)
                .as(Left(failure))
          }
        )
      )

}

object PriceUpdateService {

  final case class ProviderFailed(priceProvider: PriceProvider) derives CanEqual

  // The newest price is from the middle of a day, and a holiday can last a week
  private val OverlapDays = 10

  // More than one run manages in its time. The rest is first in the next one
  private val MaxRequests = 5000

  private val LongestWait = 1.minute

  /**
    * Waits as long as the provider asks, but not longer than a minute, and tries at most twice
    * more.
    */
  private val patient: Schedule[Any, Failure, Any] =
    Schedule
      .recurs(2)
      .zipRight(
        Schedule
          .identity[Failure]
          .whileOutput {
            case Failure.TooManyRequests(_) | Failure.Unreachable(_)                  => true
            case Failure.Refused(status)                                              => status >= 500
            case Failure.UnknownSymbol | Failure.OtherCurrency | Failure.Malformed(_) => false
          }
      )
      .addDelay {
        case Failure.TooManyRequests(retryAfter) =>
          retryAfter.getOrElse(30.seconds).max(1.second).min(LongestWait)
        case _ => 2.seconds
      }
      .jittered(1.0, 1.2)

  // Whether it says something about the provider, and not about one symbol
  private def isOfProvider(failure: Failure): Boolean = problemOf(failure) == PriceProblem.NoAnswer

  private def problemOf(failure: Failure): PriceProblem = failure match {
    case Failure.UnknownSymbol => PriceProblem.UnknownSymbol
    case Failure.OtherCurrency => PriceProblem.OtherCurrency
    case Failure.TooManyRequests(_) | Failure.Unreachable(_) | Failure.Refused(_) |
        Failure.Malformed(_) =>
      PriceProblem.NoAnswer
  }

}
