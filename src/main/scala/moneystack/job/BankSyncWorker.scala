package moneystack.job

import zio.*

import moneystack.config.BankSyncConfig
import moneystack.repository.{UsageRepository, UserDatabase}
import moneystack.repository.budget as budgetRepository
import moneystack.service.budget.{BankAccess, BankSetupService, BankSyncService, MoneyService}
import resourceserver.infra.{LogContext, PostgresDatabase}

/**
  * Connects banks and synchronizes them in the background (`deploy/bank-sync`), isolated from the
  * API Pods' memory and connection pool. Several replicas can run at once: each reserves
  * connections via `SKIP LOCKED`.
  */
object BankSyncWorker extends JobApp(BankSyncConfig.config) {

  // A bank that is being connected gets to the end: the longest request of a provider (2 minutes) and then the
  // database. Less than terminationGracePeriodSeconds in deploy/bank-sync/deployment.yaml
  override def gracefulShutdownTimeout: Duration = 150.seconds

  def work(bankSyncConfig: BankSyncConfig): RIO[Scope, Unit] =
    for {
      database <- PostgresDatabase.scoped(bankSyncConfig.database)
      _        <- database.requireTables(
             List(
               "budget.bank_connections",
               "notification.deliveries",
               "budget.heavy_storage_drift",
               "portfolio.heavy_storage_drift",
               "budget.bank_connections_setup_idx"
             )
           )
      userDatabase <- UserDatabase.make(database)
      bankAccess   <- BankAccess.scoped(bankSyncConfig.bankTokenKeys)
      moneyLayer    = ZLayer.makeSome[UserDatabase, MoneyService](
                     budgetRepository.BudgetAccountRepository.layer,
                     budgetRepository.CatalogRepository.layer,
                     budgetRepository.TransactionRepository.layer,
                     budgetRepository.BudgetPlanRepository.layer,
                     budgetRepository.ImportRepository.layer,
                     MoneyService.layer
                   )
      moneyService <- moneyLayer.build
                        .provideSomeEnvironment[Scope](_.add(userDatabase))
                        .map(_.get[MoneyService])
      bankConnectionRepository = budgetRepository.BankConnectionRepository(userDatabase)
      bankSyncService          = BankSyncService(
                          bankConnectionRepository,
                          moneyService,
                          UsageRepository(userDatabase),
                          bankSyncConfig.usage,
                          bankAccess
                        )
      bankSetupService <- BankSetupService.scoped(bankConnectionRepository, bankAccess)
      workerServer     <- WorkerServer.start(
                        bankSyncConfig.metrics,
                        Map("sync" -> 15.minutes, "setup" -> 15.minutes)
                      )
      _ <- ZIO.logInfo("Synchronizing bank connections") @@ LogContext.details(
             "rotationActive" -> bankSyncConfig.bankTokenKeys.previousKey.isDefined
           )
      // Shorter than a connection stays reserved (15 minutes), so that no other worker has it meanwhile
      _ <- repeated("bank sync", BankSyncService.ConnectionsAtOnce, bankAccess.pause, 10.minutes)(
             bankSyncService.syncDue <* workerServer.beat("sync")
           ) <&> repeated(
             "bank setup",
             BankSetupService.SetupsAtOnce,
             bankAccess.pause,
             10.minutes
           )(bankSetupService.setupDue <* workerServer.beat("setup"))
    } yield ()

  private[job] def repeated(name: String, atOnce: Int, pause: Duration, maxRound: Duration)(
      round: UIO[Int]
  ): Task[Nothing] = WorkerLoop(name, pause, maxRound).batches(atOnce, 1.second)(round)

}
