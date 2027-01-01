package moneystack.service.budget

import zio.*
import zio.metrics.{Metric, MetricLabel}

import moneystack.client.banks.{BankTokens, ConnectedProvider}
import moneystack.client.banks.BankClient.Failure
import moneystack.model.budget.*
import moneystack.repository.budget.BankConnectionRepository
import resourceserver.infra.LogContext

/**
  * Shows the tokens that users entered to the provider, and asks it which accounts there are. Runs
  * in [[moneystack.job.BankSyncWorker]], because a provider can take minutes, and no request
  * should.
  *
  * No connection to the database is held while a provider is asked.
  *
  * @param claims
  *   one permit for each connection whose tokens are being shown to the provider
  */
final class BankSetupService private (
    bankConnectionRepository: BankConnectionRepository,
    bankAccess: BankAccess,
    claims: Semaphore
) {

  import BankSetupService.*

  private val storedBankTokens = StoredBankTokens(bankConnectionRepository, bankAccess.cipher)

  /**
    * Does what has to be done, for a few connections at once.
    *
    * @return
    *   how many there were
    */
  val setupDue: UIO[Int] =
    for {
      now           <- Clock.instant
      dueBankSetups <- bankConnectionRepository.reserveSetups(SetupsAtOnce, now)
      _             <- ZIO.foreachParDiscard(dueBankSetups)(dueBankSetup =>
             // One that fails stays reserved for a while, and the others go on
             setup(dueBankSetup).catchAllCause(cause =>
               if (cause.isInterruptedOnly) ZIO.refailCause(cause)
               else
                 count(dueBankSetup.provider, "unexpected_error") *>
                   ZIO.logErrorCause("A bank was not connected", cause) @@
                   LogContext.details("bankConnectionId" -> dueBankSetup.id.value)
             )
           )
    } yield dueBankSetups.size

  private def setup(dueBankSetup: DueBankSetup): UIO[Unit] =
    storedBankTokens
      .read(dueBankSetup.id, dueBankSetup.waitingTokens.getOrElse(dueBankSetup.encryptedTokens))
      .flatMap {
        case None =>
          // A local key mismatch can resolve on the next rollout. Keep retrying.
          ZIO.logError(
            "The tokens of a bank connection can't be decrypted. Was BANK_TOKENS_KEY changed?"
          ) @@ LogContext.details("bankConnectionId" -> dueBankSetup.id.value) *>
            count(dueBankSetup.provider, "decryption_error") *>
            postpone(dueBankSetup, LongestWait)
        case Some(bankTokens) if dueBankSetup.waitingTokens.isDefined =>
          claim(dueBankSetup, bankTokens)
            .foldZIO(
              failed(dueBankSetup, _),
              ZIO.foreachDiscard(_)(connectedProvider =>
                connectedProvider.accounts.fold(
                  loadAccounts(dueBankSetup, connectedProvider.bankTokens)
                )(saveAccounts(dueBankSetup, _))
              )
            )
        case Some(bankTokens) => loadAccounts(dueBankSetup, bankTokens)
      }

  /**
    * Some tokens work only once. So from the request to the provider until its answer is stored
    * nothing can interrupt this, and a worker that stops waits for it: see
    * [[BankSetupService.scoped]].
    *
    * @return
    *   None when the user has entered other tokens meanwhile, or deleted the connection
    */
  private def claim(
      dueBankSetup: DueBankSetup,
      bankTokens: BankTokens
  ): IO[Failure, Option[ConnectedProvider]] = {
    val client = bankAccess.clients(dueBankSetup.provider)
    claims.withPermit(
      ZIO.uninterruptible(
        for {
          // In a fiber of its own, so that the time limits of the client can still end the request
          request           <- client.connect(bankTokens).interruptible.forkDaemon
          connectedProvider <- request.join
          encrypted         <-
            bankAccess.cipher.encrypt(dueBankSetup.id, connectedProvider.bankTokens)
          now      <- Clock.instant
          accepted <-
            bankConnectionRepository.acceptTokens(dueBankSetup, encrypted, now.plus(client.pause))
          _ <- count(dueBankSetup.provider, "connected")
        } yield Option.when(accepted)(connectedProvider)
      )
    )
  }

  private def loadAccounts(dueBankSetup: DueBankSetup, bankTokens: BankTokens): UIO[Unit] =
    bankAccess
      .clients(dueBankSetup.provider)
      .accounts(bankTokens)
      // The tokens were taken, whatever happens to the accounts
      .foldZIO(
        failed(dueBankSetup.copy(waitingTokens = None), _),
        saveAccounts(dueBankSetup, _)
      )

  private def saveAccounts(
      dueBankSetup: DueBankSetup,
      providerAccounts: List[ProviderAccount]
  ): UIO[Unit] =
    Clock.instant.flatMap(
      bankConnectionRepository.saveAccounts(dueBankSetup, providerAccounts, _)
    ) *> count(dueBankSetup.provider, "accounts_loaded")

  private def failed(dueBankSetup: DueBankSetup, failure: Failure): UIO[Unit] = {
    val isConnecting = dueBankSetup.waitingTokens.isDefined
    val message      =
      if (isConnecting) "A bank was not connected"
      else "The accounts of a bank connection are missing"
    BankFailureLog.warn(message, dueBankSetup.provider, failure) *>
      (failure match {
        // Providers are sometimes wrong once about tokens that they took before
        case Failure.TokensRefused if isConnecting || dueBankSetup.attempt > 1 =>
          count(dueBankSetup.provider, "tokens_refused") *> giveUp(
            dueBankSetup,
            BankConnectionProblem.TokensRefused
          )
        case _ if dueBankSetup.attempt >= MaxAttempts =>
          count(dueBankSetup.provider, "given_up") *> giveUp(
            dueBankSetup,
            // Without tokens that the provider has taken, only new ones can help
            if (isConnecting) BankConnectionProblem.TokensRefused
            else BankConnectionProblem.Unavailable
          )
        case Failure.TooManyRequests(retryAfter) =>
          count(dueBankSetup.provider, "unavailable") *>
            postpone(dueBankSetup, retryAfter.fold(1.minute)(_.max(1.minute).min(1.day)))
        case Failure.TokensRefused | Failure.Unreachable(_) | Failure.Refused(_) |
            Failure.Malformed(_) =>
          count(dueBankSetup.provider, "unavailable") *>
            postpone(dueBankSetup, waitAfter(dueBankSetup.attempt))
      })
  }

  private def giveUp(dueBankSetup: DueBankSetup, problem: BankConnectionProblem): UIO[Unit] =
    Clock.instant.flatMap(bankConnectionRepository.giveUpSetup(dueBankSetup, problem, _))

  private def postpone(dueBankSetup: DueBankSetup, wait: Duration): UIO[Unit] =
    Clock.instant.flatMap(now =>
      bankConnectionRepository.postponeSetup(dueBankSetup, now.plus(wait))
    )

}

object BankSetupService {

  private[moneystack] val SetupsAtOnce = 8

  // With the waits below: for about 10 hours
  private val MaxAttempts = 14
  private val LongestWait = 1.hour

  // 10 seconds, 1 and 6 minutes, then every hour
  private def waitAfter(attempt: Int): Duration = attempt match {
    case 1 => 10.seconds
    case 2 => 1.minute
    case 3 => 6.minutes
    case _ => LongestWait
  }

  private def count(provider: BankProvider, outcome: String): UIO[Unit] =
    Metric
      .counterInt("bank_setups_total")
      .tagged(MetricLabel("provider", provider.key), MetricLabel("outcome", outcome))
      .increment

  /**
    * The end of the scope waits until no tokens are being shown to a provider any more: what it
    * answers would be lost, and the same tokens may not work again.
    */
  def scoped(
      bankConnectionRepository: BankConnectionRepository,
      bankAccess: BankAccess
  ): URIO[Scope, BankSetupService] =
    Semaphore
      .make(SetupsAtOnce.toLong)
      .tap(claims => ZIO.addFinalizer(claims.withPermits(SetupsAtOnce.toLong)(ZIO.unit)))
      .map(new BankSetupService(bankConnectionRepository, bankAccess, _))

}
