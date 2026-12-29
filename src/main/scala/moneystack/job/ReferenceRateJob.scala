package moneystack.job

import zio.*
import zio.http.Client

import moneystack.client.europeancentralbank.EuropeanCentralBankClient
import moneystack.config.ReferenceRateConfig
import moneystack.repository.money.ReferenceRateRepository
import moneystack.service.money.ReferenceRateService
import resourceserver.infra.{CommonDatabase, CommonHttpClient}

/**
  * Loads the exchange rates of the European Central Bank once. `deploy/reference-rates` runs it
  * every day.
  */
object ReferenceRateJob extends JobApp(ReferenceRateConfig.config) {

  def work(referenceRateConfig: ReferenceRateConfig): RIO[Scope, Unit] =
    for {
      database <- CommonDatabase.scoped(referenceRateConfig.database)
      _        <- database.requireTables(List("budget.fx_rates", "portfolio.fx_rates"))
      client   <- CommonHttpClient.verifying().build
      _        <- ReferenceRateService(
             EuropeanCentralBankClient.withLimits(client.get[Client]),
             ReferenceRateRepository(database)
           )
             .update(referenceRateConfig.since)
             .mapError(failure =>
               IllegalStateException(s"The exchange rates were not loaded: $failure")
             )
    } yield ()

}
