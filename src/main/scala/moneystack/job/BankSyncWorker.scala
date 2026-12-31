package moneystack.job

import java.util.concurrent.TimeoutException

import zio.*

import moneystack.config.BankSyncConfig
import moneystack.repository.budget as budgetRepository
import moneystack.repository.UsageRepository
import moneystack.service.budget.{BankAccess, BankConnectionService, MoneyService}
import resourceserver.infra.{LogContext, PostgresDatabase}

/**
  * Synchronizes bank connections in the background (`deploy/bank-sync`), isolated from the API
  * Pods' memory and connection pool. Several replicas can run at once: each reserves connections
  * via `SKIP LOCKED`.
  */
object BankSyncWorker extends JobApp(BankSyncConfig.config) {

  def work(bankSyncConfig: BankSyncConfig): RIO[Scope, Unit] =
    for {
      database <- PostgresDatabase.scoped(bankSyncConfig.database)
      _        <- database.requireTables(
             List(
               "budget.bank_connections",
               "notification.deliveries",
               "budget.heavy_storage_drift",
               "portfolio.heavy_storage_drift"
             )
           )
      bankAccess <- BankAccess.scoped(bankSyncConfig.bankTokenKeys)
      moneyLayer  = ZLayer.makeSome[PostgresDatabase, MoneyService](
                     budgetRepository.BudgetAccountRepository.layer,
                     budgetRepository.CatalogRepository.layer,
                     budgetRepository.TransactionRepository.layer,
                     budgetRepository.BudgetPlanRepository.layer,
                     budgetRepository.ImportRepository.layer,
                     MoneyService.layer
                   )
      moneyService <- moneyLayer.build
                        .provideSomeEnvironment[Scope](_.add(database))
                        .map(_.get[MoneyService])
      service = BankConnectionService(
                  budgetRepository.BankConnectionRepository(database),
                  moneyService,
                  UsageRepository(database),
                  bankSyncConfig.usage,
                  Some(bankAccess)
                )
      workerServer <- WorkerServer.start(bankSyncConfig.metrics, Map("sync" -> 15.minutes))
      _            <- ZIO.logInfo("Synchronizing bank connections") @@ LogContext.details(
             "rotationActive" -> bankSyncConfig.bankTokenKeys.previousKey.isDefined
           )
      // Shorter than a connection stays reserved (15 minutes), so that no other worker has it meanwhile
      _ <- repeated(bankAccess.pause, 10.minutes)(service.syncDue <* workerServer.beat("sync"))
    } yield ()

  private val MaxFailures = 10

  private[moneystack] def repeated(
      pause: Duration,
      maxRound: Duration
  )(round: UIO[Int]): Task[Nothing] = {
    def next(failures: Int): Task[Nothing] =
      round.disconnect
        .timeoutFail(TimeoutException(s"bank sync round timed out after $maxRound"))(maxRound)
        .foldCauseZIO(
          cause =>
            if (cause.isInterruptedOnly) ZIO.refailCause(cause)
            else if (failures + 1 >= MaxFailures) ZIO.refailCause(cause)
            else
              ZIO.logErrorCause("A bank sync round failed", cause) *>
                ZIO.sleep(pause.max(30.seconds)) *> next(failures + 1),
          count =>
            ZIO.sleep(
              if (count >= BankConnectionService.ConnectionsAtOnce) 1.second else pause
            ) *> next(0)
        )
    next(0)
  }

}
