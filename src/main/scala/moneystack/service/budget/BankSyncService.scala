package moneystack.service.budget

import java.time.{Instant, LocalDate, ZoneOffset}

import zio.*
import zio.metrics.{Metric, MetricLabel}

import moneystack.client.banks.{AccountStatement, BankClient, BankStatements, WantedAccount}
import moneystack.client.banks.BankClient.Failure
import moneystack.config.UsageConfig
import moneystack.model.budget.*
import moneystack.repository.{UsageRepository, UserDatabase}
import moneystack.repository.budget.BankConnectionRepository
import resourceserver.infra.{HttpClient, LogContext}
import resourceserver.model.jose.Subject

/**
  * Loads the transactions of users' banks, twice a day, into the budget accounts that they chose.
  * Runs in [[moneystack.job.BankSyncWorker]].
  *
  * No connection to the database is held while a provider is asked.
  */
final class BankSyncService(
    bankConnectionRepository: BankConnectionRepository,
    moneyService: MoneyService,
    usageRepository: UsageRepository,
    usageConfig: UsageConfig,
    bankAccess: BankAccess
) {

  import BankSyncService.*

  private val storedBankTokens =
    StoredBankTokens(bankConnectionRepository, bankAccess.cipher)

  /**
    * Loads one part for each connection whose turn it is, for a few at once.
    *
    * @return
    *   how many there were
    */
  val syncDue: UIO[Int] =
    for {
      now                <- Clock.instant
      dueBankConnections <- bankConnectionRepository.reserve(ConnectionsAtOnce, now)
      _                  <- ZIO.foreachParDiscard(dueBankConnections)(dueBankConnection =>
             // One that fails stays reserved for a while, and the others go on
             Metric
               .counterInt("bank_sync_attempts_total")
               .tagged(MetricLabel("provider", dueBankConnection.provider.key))
               .increment *>
               step(dueBankConnection)
                 .catchSomeDefect {
                   // Deletion will remove this connection. Leave the reservation in place.
                   case error if error eq UserDatabase.BeingDeleted =>
                     syncRoundMetric(dueBankConnection.provider, "deleting").increment
                 }
                 .catchAllCause(cause =>
                   if (cause.isInterruptedOnly) ZIO.refailCause(cause)
                   else
                     syncRoundMetric(dueBankConnection.provider, "unexpected_error").increment *>
                       ZIO.logErrorCause("A bank connection was not synchronized", cause) @@
                       LogContext.details("bankConnectionId" -> dueBankConnection.id.value)
                 )
           )
    } yield dueBankConnections.size

  private def step(dueBankConnection: DueBankConnection): UIO[Unit] = {
    val client = bankAccess.clients(dueBankConnection.provider)
    for {
      now  <- Clock.instant
      full <- storageFull(dueBankConnection.ownerId)
      _    <-
        if (dueBankConnection.accounts.isEmpty)
          bankConnectionRepository.endStep(dueBankConnection, None, None, client.pause, now)
        else if (full) endFull(dueBankConnection, now)
        else
          storedBankTokens
            .read(dueBankConnection.id, dueBankConnection.encryptedTokens)
            .flatMap {
              case None =>
                // A local key mismatch can resolve on the next rollout. Keep retrying.
                ZIO.logError(
                  "The tokens of a bank connection can't be decrypted. Was BANK_TOKENS_KEY changed?"
                ) @@ LogContext.details("bankConnectionId" -> dueBankConnection.id.value) *>
                  syncRoundMetric(dueBankConnection.provider, "decryption_error").increment *>
                  bankConnectionRepository.postpone(
                    dueBankConnection,
                    BankConnectionProblem.Unavailable,
                    None,
                    now.plus(RetryAfter),
                    now
                  )
              case Some(bankTokens) =>
                client
                  .transactions(
                    bankTokens,
                    dueBankConnection.accounts
                      .map(account => WantedAccount(account.providerAccountId, account.loadFrom)),
                    now
                  )
                  .foldZIO(
                    failed(dueBankConnection, client, _),
                    bankStatements => loaded(dueBankConnection, client, bankStatements, now)
                  )
            }
    } yield ()
  }

  private def loaded(
      dueBankConnection: DueBankConnection,
      client: BankClient,
      bankStatements: BankStatements,
      startedAt: Instant
  ): UIO[Unit] = {
    val statementsOfAccounts = for {
      accountStatement <- bankStatements.accountStatements
      dueBankAccount   <-
        dueBankConnection.accounts.find(_.providerAccountId == accountStatement.id)
    } yield (dueBankAccount, accountStatement)
    val failedAccounts = dueBankConnection.accounts.filter(dueBankAccount =>
      bankStatements.failedAccountIds.contains(dueBankAccount.providerAccountId)
    )
    val problem =
      if (bankStatements.bankLoginNeeded) Some(BankConnectionProblem.BankLoginNeeded)
      else
        Option.when(bankStatements.detail.isDefined || failedAccounts.nonEmpty)(
          BankConnectionProblem.Unavailable
        )
    for {
      _    <- ZIO.foreachDiscard(failedAccounts)(bankConnectionRepository.recordFailed)
      full <- ZIO.foldLeft(statementsOfAccounts)(false) {
                case (true, _)                            => ZIO.succeed(true)
                case (false, (account, accountStatement)) =>
                  recordStatement(dueBankConnection, account, accountStatement, startedAt)
                    .map(complete => !complete)
              }
      now <- Clock.instant
      _   <-
        if (full) endFull(dueBankConnection, now)
        else if (statementsOfAccounts.isEmpty && failedAccounts.isEmpty)
          syncRoundMetric(dueBankConnection.provider, "unavailable").increment *>
            bankConnectionRepository.postpone(
              dueBankConnection,
              problem.getOrElse(BankConnectionProblem.Unavailable),
              bankStatements.detail,
              now.plus(BankConnectionRepository.Interval),
              now
            )
        else
          bankConnectionRepository
            .endStep(dueBankConnection, problem, bankStatements.detail, client.pause, now) *>
            syncRoundMetric(
              dueBankConnection.provider,
              problem.map(_.key).getOrElse("ok")
            ).increment
    } yield ()
  }

  /**
    * In parts, so that no transaction in the database is long, and nobody gets much more than they
    * may store.
    *
    * @return
    *   false if the user has stored as much as they may
    */
  private def recordStatement(
      dueBankConnection: DueBankConnection,
      dueBankAccount: DueBankAccount,
      accountStatement: AccountStatement,
      startedAt: Instant
  ): UIO[Boolean] = {
    val wanted = accountStatement.transactions
      .filterNot(_.date.isBefore(dueBankAccount.since))
      .distinctBy(_.id)
    for {
      fresh <- bankConnectionRepository
                 .notLoaded(dueBankAccount.id, wanted.map(_.id))
                 .map(ids => wanted.filter(transaction => ids(transaction.id)).sortBy(_.date))
      complete <- ZIO.foldLeft(fresh.grouped(TransactionsAtOnce).toList)(true) {
                    case (false, _)   => ZIO.succeed(false)
                    case (true, part) =>
                      storageFull(dueBankConnection.ownerId).flatMap(full =>
                        if (full) ZIO.succeed(false)
                        else recordPart(dueBankConnection, dueBankAccount, part).as(true)
                      )
                  }
      done     = !accountStatement.until.isBefore(startedAt)
      loadFrom =
        // Banks hand out some of them days late
        if (done)
          Ordering[Instant].max(
            accountStatement.until.minus(Overlap),
            Ordering[Instant].min(startOf(dueBankAccount.since), accountStatement.until)
          )
        else accountStatement.until
      _ <- bankConnectionRepository.recordLoaded(dueBankAccount, loadFrom, done).when(complete)
    } yield complete
  }

  private def recordPart(
      dueBankConnection: DueBankConnection,
      dueBankAccount: DueBankAccount,
      providerTransactions: List[ProviderTransaction]
  ): UIO[Unit] = {
    val statementRows = providerTransactions.zipWithIndex.map((providerTransaction, index) =>
      providerTransaction.id ->
        statementRow(dueBankConnection.provider, dueBankAccount, providerTransaction, index + 1)
    )
    moneyService
      .bankTransactions(
        dueBankConnection.ownerId,
        dueBankAccount.budgetAccountId,
        statementRows.flatMap((_, row) => row.toOption)
      )
      .foldZIO(
        // The budget account was deleted meanwhile, and the link with it
        _ => ZIO.unit,
        transactions => {
          val byKey = transactions.flatMap(t => t.importKey.map(_ -> t)).toMap
          for {
            now   <- Clock.instant
            count <-
              bankConnectionRepository.record(
                dueBankConnection.ownerId,
                dueBankAccount,
                statementRows.map((id, row) =>
                  id -> row.toOption.flatMap(r => byKey.get(r.key(dueBankAccount.budgetAccountId)))
                ),
                now
              )
            _ <- loadedTransactionsMetric(dueBankConnection.provider)
                   .incrementBy(count.getOrElse(0))
                   .when(count.exists(_ > 0))
            _ <- ZIO.logInfo("Bank transactions loaded") @@
                   LogContext.details(
                     "provider"         -> dueBankConnection.provider.key,
                     "bankConnectionId" -> dueBankConnection.id.value,
                     "count"            -> count.getOrElse(0)
                   )
          } yield ()
        }
      )
  }

  private def failed(
      dueBankConnection: DueBankConnection,
      client: BankClient,
      failure: Failure
  ): UIO[Unit] =
    BankFailureLog.warn(
      "A bank connection was not synchronized",
      dueBankConnection.provider,
      failure
    ) *>
      Clock.instant.flatMap(now =>
        failure match {
          case Failure.TokensRefused               => refused(dueBankConnection, now)
          case Failure.TooManyRequests(retryAfter) =>
            unavailable(
              dueBankConnection,
              retryAfter.fold(RetryAfter)(_.max(RetryAfter).min(1.day)),
              now
            )
          case Failure.Unreachable(
                HttpClient.Failure.TransportError(_) | HttpClient.Failure.TimedOut
              ) =>
            unavailable(dueBankConnection, RetryAfter, now)
          case Failure.Refused(status) if status >= 500 =>
            unavailable(dueBankConnection, RetryAfter, now)
          case Failure.Unreachable(HttpClient.Failure.TooLarge) | Failure.Refused(_) |
              Failure.Malformed(_) =>
            // Only single-account providers fail a whole request for one broken account (e.g. a closed one)
            ZIO
              .foreachDiscard(dueBankConnection.accounts.headOption)(
                bankConnectionRepository.recordFailed
              )
              .when(client.oneAccountPerRequest) *> unavailable(dueBankConnection, RetryAfter, now)
        }
      )

  private def refused(dueBankConnection: DueBankConnection, now: Instant): UIO[Unit] =
    syncRoundMetric(dueBankConnection.provider, "tokens_refused").increment *>
      bankConnectionRepository.recordRefusal(dueBankConnection, now.plus(RetryAfter), now)

  private def unavailable(
      dueBankConnection: DueBankConnection,
      wait: Duration,
      now: Instant
  ): UIO[Unit] =
    syncRoundMetric(dueBankConnection.provider, "unavailable").increment *>
      bankConnectionRepository.postpone(
        dueBankConnection,
        BankConnectionProblem.Unavailable,
        None,
        now.plus(wait),
        now
      )

  private def endFull(dueBankConnection: DueBankConnection, now: Instant): UIO[Unit] =
    syncRoundMetric(dueBankConnection.provider, "storage_full").increment *>
      bankConnectionRepository.postpone(
        dueBankConnection,
        BankConnectionProblem.StorageFull,
        None,
        now.plus(BankConnectionRepository.Interval),
        now
      )

  private def storageFull(user: Subject): UIO[Boolean] =
    usageRepository.storedBy(user).map(_.reaches(usageConfig.maxStored))

}

object BankSyncService {

  private val Overlap                       = 14.days
  private val RetryAfter                    = 1.hour
  private[moneystack] val ConnectionsAtOnce = 4
  private val TransactionsAtOnce            = 500

  /**
    * A day earlier, because of the time zones.
    */
  private[budget] def startOf(date: LocalDate): Instant =
    date.minusDays(1L).atStartOfDay(ZoneOffset.UTC).toInstant

  /**
    * Left for one that no transaction can hold, such as one over nothing.
    */
  private def statementRow(
      provider: BankProvider,
      dueBankAccount: DueBankAccount,
      providerTransaction: ProviderTransaction,
      line: Int
  ): Either[String, StatementRow] = {
    val merchant    = providerTransaction.merchant.map(BankClient.cleaned).filter(_.nonEmpty)
    val description = BankClient.cleaned(providerTransaction.description)
    StatementRow
      .of(
        line,
        providerTransaction.date,
        providerTransaction.amount,
        List(description, merchant.getOrElse("")).find(_.nonEmpty).getOrElse("Bank transaction"),
        None,
        providerTransaction.note.map(BankClient.cleaned),
        // With the account: the same id can be in another one that goes into the same budget account
        Some(
          s"${provider.key}|${dueBankAccount.providerAccountId.value}|${providerTransaction.id.value}"
        )
      )
      .map(_.copy(payee = merchant))
  }

  private def syncRoundMetric(provider: BankProvider, outcome: String) =
    Metric
      .counterInt("bank_sync_rounds_total")
      .tagged(MetricLabel("provider", provider.key), MetricLabel("outcome", outcome))

  private def loadedTransactionsMetric(provider: BankProvider) =
    Metric
      .counterInt("bank_sync_transactions_total")
      .tagged(MetricLabel("provider", provider.key))

}
