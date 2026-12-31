package moneystack.service.money

import java.time.LocalDate

import zio.*

import moneystack.client.europeancentralbank.EuropeanCentralBankClient
import moneystack.client.europeancentralbank.EuropeanCentralBankClient.Failure
import moneystack.repository.money.ReferenceRateRepository
import resourceserver.infra.{LogContext, RetrySchedules}

/**
  * Copies the reference rates of the European Central Bank to our tables. Doing it again changes
  * nothing.
  */
final class ReferenceRateService(
    europeanCentralBankClient: EuropeanCentralBankClient,
    referenceRateRepository: ReferenceRateRepository
) {

  import ReferenceRateService.*

  /**
    * @param since
    *   the first day. None for the last 90 days, so that runs that failed are made up for
    * @return
    *   how many rows were added or corrected
    */
  def update(since: Option[LocalDate]): IO[Failure, Int] =
    for {
      fxQuotes <- europeanCentralBankClient
                    .rates(since)
                    .retry(RetrySchedules.startupBackoff.whileInput[Failure](_.isTemporary))
      changed <-
        ZIO
          .foreach(fxQuotes.grouped(BatchSize).toList)(referenceRateRepository.store)
          .map(_.sum)
      _ <- ZIO.logInfo("The exchange rates are up to date") @@
             LogContext.details(
               "rates"   -> fxQuotes.size,
               "changed" -> changed,
               "newest"  -> fxQuotes.map(_.date).maxOption.getOrElse("none")
             )
    } yield changed

}

object ReferenceRateService {

  // All rates since 1999 are over 200,000: too many to wait for in one statement
  private val BatchSize = 10000

}
