package moneystack.service.budget

import java.time.{Instant, LocalDate, ZoneOffset}
import java.util.UUID

import zio.*
import zio.metrics.{Metric, MetricLabel}

import moneystack.client.banks.{
  AccountStatement,
  BankClient,
  BankStatements,
  BankTokens,
  ConnectedProvider,
  WantedAccount
}
import moneystack.client.banks.BankClient.Failure
import moneystack.config.UsageConfig
import moneystack.model.budget.*
import moneystack.model.error.BankConnectionError
import moneystack.model.Title
import moneystack.repository.budget.BankConnectionRepository
import moneystack.repository.UsageRepository
import resourceserver.infra.{HttpClient, LogContext}
import resourceserver.model.jose.Subject

/**
  * Loads the transactions of users' banks, twice a day, into the budget accounts that they chose.
  *
  * No connection to the database is held while a provider is asked.
  */
final class BankConnectionService(
    bankConnectionRepository: BankConnectionRepository,
    moneyService: MoneyService,
    usageRepository: UsageRepository,
    usageConfig: UsageConfig,
    bankAccess: Option[BankAccess]
) {

  import BankConnectionService.*

  def list(owner: Subject): UIO[List[BankConnectionView]] = bankConnectionRepository.list(owner)

  /**
    * Stores the tokens as soon as the provider has taken them: some can be used only once.
    */
  def connect(
      owner: Subject,
      provider: BankProvider,
      name: Option[Title],
      bankTokens: BankTokens
  ): IO[BankConnectionError, BankConnectionView] =
    for {
      access       <- accessOrFail
      room         <- bankConnectionRepository.hasRoom(owner)
      _            <- ZIO.fail(BankConnectionError.TooManyBankConnections).unless(room)
      client        = access.clients(provider)
      startedNanos <- Clock.nanoTime
      id           <- ZIO.succeed(BankConnectionId(UUID.randomUUID()))
      // From the answer of the provider until it is stored nothing can interrupt it
      connectedProvider <- ZIO.uninterruptibleMask(restore =>
                             for {
                               connectedProvider <-
                                 restore(client.connect(bankTokens)).mapError(refusal(provider, _))
                               now       <- Clock.instant
                               encrypted <- access.cipher.encrypt(id, connectedProvider.bankTokens)
                               created   <- bankConnectionRepository.create(
                                            owner,
                                            BankConnection(
                                              id,
                                              provider,
                                              name.getOrElse(defaultName(provider)),
                                              now,
                                              None,
                                              now.plus(client.pause),
                                              None,
                                              None
                                            ),
                                            encrypted
                                          )
                               _ <- ZIO
                                      .fail(BankConnectionError.TooManyBankConnections)
                                      .unless(created)
                             } yield connectedProvider
                           )
      _                  <- saveAccounts(id, provider, access, startedNanos, connectedProvider)
      bankConnectionView <- found(owner, id)
    } yield bankConnectionView

  /**
    * New tokens for a connection whose old ones don't work any more.
    */
  def replaceTokens(
      owner: Subject,
      bankConnectionId: BankConnectionId,
      bankTokens: BankTokens
  ): IO[BankConnectionError, BankConnectionView] =
    for {
      access            <- accessOrFail
      (provider, _)     <- storedTokens(owner, bankConnectionId)
      client             = access.clients(provider)
      startedNanos      <- Clock.nanoTime
      connectedProvider <-
        ZIO.uninterruptibleMask(restore =>
          for {
            connectedProvider <- restore(client.connect(bankTokens)).mapError(refusal(provider, _))
            encrypted         <- access.cipher.encrypt(bankConnectionId, connectedProvider.bankTokens)
            now               <- Clock.instant
            replaced          <- bankConnectionRepository
                          .replaceTokens(owner, bankConnectionId, encrypted, now.plus(client.pause))
            _ <- notFound(bankConnectionId).unless(replaced)
          } yield connectedProvider
        )
      _                  <- saveAccounts(bankConnectionId, provider, access, startedNanos, connectedProvider)
      bankConnectionView <- found(owner, bankConnectionId)
    } yield bankConnectionView

  /**
    * The connection is stored already, and its token may be used up. So the accounts only get the
    * time that is left: otherwise the request could be cut off, and the user would see an error for
    * a connection that exists. What is missing, they can ask for with `refresh`.
    */
  private def saveAccounts(
      bankConnectionId: BankConnectionId,
      provider: BankProvider,
      access: BankAccess,
      startedNanos: Long,
      connectedProvider: ConnectedProvider
  ): UIO[Unit] = {
    val askProvider = Clock.nanoTime.flatMap { nowNanos =>
      val timeLeft = access.connectTime.minusNanos(nowNanos - startedNanos).max(Duration.Zero)
      access
        .clients(provider)
        .accounts(connectedProvider.bankTokens)
        .disconnect
        .timeoutFail(Failure.Unreachable(HttpClient.Failure.TimedOut))(timeLeft)
    }
    ZIO
      .fromOption(connectedProvider.accounts)
      .orElse(askProvider)
      .foldZIO(
        failure => logFailure("The accounts of a bank connection are missing", provider, failure),
        providerAccounts =>
          Clock.instant.flatMap(
            bankConnectionRepository.saveAccounts(bankConnectionId, providerAccounts, _)
          )
      )
  }

  /**
    * Asks the provider which accounts there are, and for their balances.
    */
  def refresh(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): IO[BankConnectionError, BankConnectionView] =
    for {
      access                <- accessOrFail
      (provider, encrypted) <- storedTokens(owner, bankConnectionId)
      bankTokens            <- decryptAndRotate(access, bankConnectionId, encrypted)
                      .someOrFail(BankConnectionError.ProviderUnavailable)
      providerAccounts <-
        access.clients(provider).accounts(bankTokens).mapError(refusal(provider, _))
      now                <- Clock.instant
      _                  <- bankConnectionRepository.saveAccounts(bankConnectionId, providerAccounts, now)
      bankConnectionView <- found(owner, bankConnectionId)
    } yield bankConnectionView

  /**
    * Chooses where the transactions of a bank account go.
    */
  def link(
      owner: Subject,
      bankConnectionId: BankConnectionId,
      connectedBankAccountId: ConnectedBankAccountId,
      bankAccountLink: BankAccountLink
  ): IO[BankConnectionError, BankConnectionView] =
    for {
      access        <- accessOrFail
      (provider, _) <- storedTokens(owner, bankConnectionId)
      now           <- Clock.instant
      today          = now.atZone(ZoneOffset.UTC).toLocalDate
      since          = bankAccountLink.since
                .filter(_.isAfter(today.minusDays(OldestDays)))
                .getOrElse(
                  if (bankAccountLink.since.isDefined) today.minusDays(OldestDays)
                  else today.minusDays(FirstDays)
                )
      _ <- bankConnectionRepository.link(
             owner,
             bankConnectionId,
             connectedBankAccountId,
             bankAccountLink.budgetAccountId,
             since,
             Ordering[Instant].min(startOf(since), now),
             now.plus(access.clients(provider).pause)
           )
      bankConnectionView <- found(owner, bankConnectionId)
    } yield bankConnectionView

  def delete(owner: Subject, bankConnectionId: BankConnectionId): IO[BankConnectionError, Unit] =
    bankConnectionRepository
      .delete(owner, bankConnectionId)
      .flatMap(deleted => notFound(bankConnectionId).unless(deleted).unit)

  /**
    * Loads what is new soon, without waiting for the usual time.
    */
  def requestSync(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): IO[BankConnectionError, Unit] =
    for {
      _         <- accessOrFail
      _         <- storedTokens(owner, bankConnectionId)
      now       <- Clock.instant
      requested <- bankConnectionRepository.requestSync(owner, bankConnectionId, now)
      _         <- ZIO.fail(BankConnectionError.SyncedJustNow).unless(requested)
    } yield ()

  /**
    * Loads one part for each connection whose turn it is, for a few at once.
    *
    * @return
    *   how many there were
    */
  val syncDue: UIO[Int] =
    ZIO.foreach(bankAccess)(syncDue(_)).map(_.getOrElse(0))

  private def syncDue(access: BankAccess): UIO[Int] =
    for {
      now                <- Clock.instant
      dueBankConnections <- bankConnectionRepository.reserve(ConnectionsAtOnce, now)
      _                  <- ZIO.foreachParDiscard(dueBankConnections)(dueBankConnection =>
             // One that fails stays reserved for a while, and the others go on
             Metric
               .counterInt("bank_sync_attempts_total")
               .tagged(MetricLabel("provider", dueBankConnection.provider.key))
               .increment *>
               step(access, dueBankConnection).catchAllCause(cause =>
                 if (cause.isInterruptedOnly) ZIO.refailCause(cause)
                 else
                   syncRoundMetric(dueBankConnection.provider, "unexpected_error").increment *>
                     ZIO.logErrorCause("A bank connection was not synchronized", cause) @@
                     LogContext.details("bankConnectionId" -> dueBankConnection.id.value)
               )
           )
    } yield dueBankConnections.size

  private def step(access: BankAccess, dueBankConnection: DueBankConnection): UIO[Unit] = {
    val client = access.clients(dueBankConnection.provider)
    for {
      now  <- Clock.instant
      full <- storageFull(dueBankConnection.ownerId)
      _    <-
        if (dueBankConnection.accounts.isEmpty)
          bankConnectionRepository.endStep(dueBankConnection, None, None, client.pause, now)
        else if (full) endFull(dueBankConnection, now)
        else
          decryptAndRotate(access, dueBankConnection.id, dueBankConnection.encryptedTokens)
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

  private def decryptAndRotate(
      access: BankAccess,
      bankConnectionId: BankConnectionId,
      encrypted: Array[Byte]
  ): UIO[Option[BankTokens]] =
    access.cipher.decryptCheckingKey(bankConnectionId, encrypted) match {
      case None                      => ZIO.none
      case Some((bankTokens, false)) => ZIO.some(bankTokens)
      case Some((bankTokens, true))  =>
        access.cipher
          .encrypt(bankConnectionId, bankTokens)
          .flatMap(reEncrypted =>
            bankConnectionRepository.updateEncryptedTokens(bankConnectionId, encrypted, reEncrypted)
          )
          .as(Some(bankTokens))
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
    logFailure("A bank connection was not synchronized", dueBankConnection.provider, failure) *>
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

  private val accessOrFail: IO[BankConnectionError, BankAccess] =
    ZIO.fromOption(bankAccess).orElseFail(BankConnectionError.NotSetUp)

  private def storedTokens(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): IO[BankConnectionError, (BankProvider, Array[Byte])] =
    bankConnectionRepository
      .tokens(owner, bankConnectionId)
      .someOrElseZIO(notFound(bankConnectionId))

  private def found(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): IO[BankConnectionError, BankConnectionView] =
    bankConnectionRepository
      .list(owner)
      .map(_.find(_.bankConnection.id == bankConnectionId))
      .someOrElseZIO(notFound(bankConnectionId))

  private def notFound(bankConnectionId: BankConnectionId): IO[BankConnectionError, Nothing] =
    ZIO.fail(BankConnectionError.BankConnectionNotFound(bankConnectionId))

  private def refusal(provider: BankProvider, failure: Failure): BankConnectionError =
    failure match {
      case Failure.TokensRefused                                              => BankConnectionError.TokensRefused(provider)
      case Failure.TooManyRequests(_)                                         => BankConnectionError.TooManyRequests
      case Failure.Unreachable(_) | Failure.Refused(_) | Failure.Malformed(_) =>
        BankConnectionError.ProviderUnavailable
    }

}

object BankConnectionService {

  // How far back the first time goes, and how far a user may choose
  private val FirstDays  = 180L
  private val OldestDays = 730L

  private val Overlap                       = 14.days
  private val RetryAfter                    = 1.hour
  private[moneystack] val ConnectionsAtOnce = 4
  private val TransactionsAtOnce            = 500

  // A day earlier, because of the time zones
  private def startOf(date: LocalDate): Instant =
    date.minusDays(1L).atStartOfDay(ZoneOffset.UTC).toInstant

  private def defaultName(provider: BankProvider): Title = provider match {
    case BankProvider.SimpleFin => Title("SimpleFIN")
    case BankProvider.LunchFlow => Title("Lunch Flow")
    case BankProvider.Monobank  => Title("Monobank")
    case BankProvider.Akahu     => Title("Akahu")
  }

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

  private def logFailure(message: String, provider: BankProvider, failure: Failure): UIO[Unit] = {
    val (reason, cause) = failure match {
      case Failure.TokensRefused      => ("tokens refused", None)
      case Failure.TooManyRequests(_) => ("too many requests", None)
      case Failure.Unreachable(cause) => (s"unreachable: ${kindOf(cause)}", None)
      case Failure.Refused(status)    => (s"status $status", None)
      case Failure.Malformed(problem) => ("unexpected answer", Some(problem))
    }
    ZIO.logWarning(message) @@ LogContext.details(
      (List("provider" -> provider.key, "reason" -> reason) ++ cause.map("problem" -> _))*
    )
  }

  // Not the exception itself, whose message can have the address that a user gave us
  private def kindOf(cause: HttpClient.Failure): String = {
    import HttpClient.Failure.*
    cause match {
      case TransportError(exception) => exception.getClass.getSimpleName
      case TimedOut                  => "timed out"
      case TooLarge                  => "answer too large"
    }
  }

  private def syncRoundMetric(provider: BankProvider, outcome: String) =
    Metric
      .counterInt("bank_sync_rounds_total")
      .tagged(MetricLabel("provider", provider.key), MetricLabel("outcome", outcome))

  private def loadedTransactionsMetric(provider: BankProvider) =
    Metric
      .counterInt("bank_sync_transactions_total")
      .tagged(MetricLabel("provider", provider.key))

  /**
    * For the API server, which handles interactive connection endpoints without running the
    * background sync loop. [[moneystack.job.BankSyncWorker]] runs [[syncDue]] in its own process.
    */
  def layer(
      bankAccess: Option[BankAccess]
  ): URLayer[
    BankConnectionRepository & MoneyService & UsageRepository & UsageConfig,
    BankConnectionService
  ] =
    ZLayer.fromFunction(
      BankConnectionService(_, _, _, _, bankAccess)
    )

}
