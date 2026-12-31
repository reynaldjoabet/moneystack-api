package moneystack.repository.budget

import java.time.{Instant, LocalDate, ZoneOffset}
import java.util.UUID

import zio.*

import moneystack.model.budget.*
import moneystack.model.error.BankConnectionError
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.{NewNotification, NotificationKind}
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import moneystack.repository.notification.NotificationRepository
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * The connections to banks, and whose turn it is. The tokens are encrypted before they get here.
  */
final class BankConnectionRepository(database: PostgresDatabase) {

  import BankConnectionRepository.*

  def tokenBatch(after: Option[BankConnectionId]): UIO[List[(BankConnectionId, Array[Byte])]] =
    database.connectOrDie {
      val cursor = after.fold(sql"TRUE")(id => sql"id > $id")
      sql"""SELECT id, encrypted_tokens FROM budget.bank_connections
            WHERE $cursor ORDER BY id LIMIT 100"""
        .query[(BankConnectionId, Array[Byte])]
        .run()
        .toList
    }

  def list(owner: Subject): UIO[List[BankConnectionView]] =
    database.connectOrDie {
      val bankConnections =
        sql"""SELECT $ConnectionColumns FROM budget.bank_connections WHERE owner_id = $owner
              ORDER BY created_at, id LIMIT $MaxConnections""".query[BankConnection].run().toList
      val bankAccounts =
        sql"""SELECT $AccountColumns FROM budget.connected_bank_accounts
              WHERE bank_connection_id = ANY(${bankConnections.map(_.id)})
              ORDER BY institution NULLS LAST, name, id""".query[ConnectedBankAccount].run().toList
      val accountsOf = bankAccounts.groupBy(_.bankConnectionId)
      bankConnections.map(bankConnection =>
        BankConnectionView(bankConnection, accountsOf.getOrElse(bankConnection.id, Nil))
      )
    }

  /**
    * False when the user has as many as they may.
    */
  def create(
      owner: Subject,
      bankConnection: BankConnection,
      encryptedTokens: Array[Byte]
  ): UIO[Boolean] =
    database.transactOrDie {
      // One at a time for each user, or several requests at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('bank connections:' || $owner, 0))) AS l"
          .query[Int]
          .run()
      import bankConnection.*
      sql"""INSERT INTO budget.bank_connections
              (id, owner_id, provider, name, encrypted_tokens, created_at, next_sync_at)
            SELECT $id, $owner, $provider, $name, $encryptedTokens, $createdAt, $nextSyncAt
            WHERE (SELECT count(*) FROM budget.bank_connections WHERE owner_id = $owner) < $MaxConnections""".update
        .run() == 1
    }

  def hasRoom(owner: Subject): UIO[Boolean] =
    database.connectOrDie(
      sql"SELECT count(*) FROM budget.bank_connections WHERE owner_id = $owner"
        .query[Long]
        .run()
        .sum < MaxConnections
    )

  /**
    * The provider and the encrypted tokens.
    */
  def tokens(
      owner: Subject,
      bankConnectionId: BankConnectionId
  ): UIO[Option[(BankProvider, Array[Byte])]] =
    database.connectOrDie(
      sql"""SELECT provider, encrypted_tokens FROM budget.bank_connections
            WHERE id = $bankConnectionId AND owner_id = $owner"""
        .query[(BankProvider, Array[Byte])]
        .run()
        .headOption
    )

  /**
    * With new tokens a connection starts again where it stopped. False if it is gone.
    */
  def replaceTokens(
      owner: Subject,
      bankConnectionId: BankConnectionId,
      encryptedTokens: Array[Byte],
      nextSyncAt: Instant
  ): UIO[Boolean] =
    database.connectOrDie(
      sql"""UPDATE budget.bank_connections
            SET encrypted_tokens = $encryptedTokens, next_sync_at = $nextSyncAt, refusals = 0, problem = NULL,
                problem_detail = NULL, reserved_until = NULL, reservations = reservations + 1
            WHERE id = $bankConnectionId AND owner_id = $owner""".update.run() == 1
    )

  /**
    * Re-encrypts tokens under the active key during rotation without changing sync state, and
    * without overwriting a concurrent token replacement.
    */
  def updateEncryptedTokens(
      bankConnectionId: BankConnectionId,
      previousEncrypted: Array[Byte],
      encryptedTokens: Array[Byte]
  ): UIO[Unit] =
    database
      .connectOrDie(
        sql"""UPDATE budget.bank_connections SET encrypted_tokens = $encryptedTokens
              WHERE id = $bankConnectionId AND encrypted_tokens = $previousEncrypted""".update.run()
      )
      .unit

  /**
    * What the provider says now. An account that it doesn't name any more stays if it has a budget
    * account, because the bank may only be away for a while.
    */
  def saveAccounts(
      bankConnectionId: BankConnectionId,
      providerAccounts: List[ProviderAccount],
      now: Instant
  ): UIO[Unit] =
    database.transactOrDie {
      val known =
        sql"SELECT id FROM budget.bank_connections WHERE id = $bankConnectionId FOR NO KEY UPDATE"
          .query[BankConnectionId]
          .run()
      if (known.nonEmpty) {
        val kept = providerAccounts.take(MaxAccounts)
        kept.foreach { providerAccount =>
          import providerAccount.*
          // An account that has a budget account keeps its currency: that of the budget account
          val _ =
            sql"""INSERT INTO budget.connected_bank_accounts AS a
                    (id, bank_connection_id, provider_account_id, name, institution, currency, balance_minor, balance_at)
                  VALUES (uuidv7(), $bankConnectionId, $id, $name, $institution, $currency, $balanceMinor,
                          ${balanceMinor.map(_ => now)})
                  ON CONFLICT (bank_connection_id, provider_account_id) DO UPDATE
                  SET name = excluded.name, institution = excluded.institution, balance_minor = excluded.balance_minor,
                      balance_at = excluded.balance_at,
                      currency = CASE WHEN a.account_id IS NULL THEN excluded.currency ELSE a.currency END""".update
              .run()
        }
        val keptIds: List[String] = kept.map(_.id.value)
        val _                     =
          sql"""DELETE FROM budget.connected_bank_accounts
                WHERE bank_connection_id = $bankConnectionId AND account_id IS NULL
                  AND NOT provider_account_id = ANY($keptIds)""".update.run()
      }
    }

  /**
    * @param loadFrom
    *   when the first request begins, if the account is linked
    */
  def link(
      owner: Subject,
      bankConnectionId: BankConnectionId,
      connectedBankAccountId: ConnectedBankAccountId,
      budgetAccountId: Option[BudgetAccountId],
      since: LocalDate,
      loadFrom: Instant,
      nextSyncAt: Instant
  ): IO[BankConnectionError, Unit] =
    database.transactOrRollback {
      val connections =
        sql"""SELECT id FROM budget.bank_connections WHERE id = $bankConnectionId AND owner_id = $owner
              FOR NO KEY UPDATE""".query[BankConnectionId].run()
      for {
        _ <- connections.headOption.toRight(
               BankConnectionError.BankConnectionNotFound(bankConnectionId)
             )
        (currency, previousId) <-
          sql"""SELECT currency, account_id FROM budget.connected_bank_accounts
                WHERE id = $connectedBankAccountId AND bank_connection_id = $bankConnectionId"""
            .query[(CurrencyCode, Option[BudgetAccountId])]
            .run()
            .headOption
            .toRight(BankConnectionError.ConnectedBankAccountNotFound(connectedBankAccountId))
        _ <- budgetAccountId.fold[Either[BankConnectionError, Unit]](Right(()))(id =>
               sql"SELECT currency FROM budget.accounts WHERE id = $id AND owner_id = $owner"
                 .query[CurrencyCode]
                 .run()
                 .headOption
                 .toRight(BankConnectionError.BudgetAccountNotFound(id))
                 .flatMap(found =>
                   Either.cond(found == currency, (), BankConnectionError.OtherCurrency)
                 )
             )
      } yield {
        // The other budget account gets all of them
        if (budgetAccountId != previousId) {
          val _ =
            sql"""DELETE FROM budget.loaded_bank_transactions
                  WHERE connected_bank_account_id = $connectedBankAccountId""".update.run()
        }
        val linked = budgetAccountId.isDefined
        PostgresDatabase.expectOneRow(
          sql"""UPDATE budget.connected_bank_accounts
                SET account_id = $budgetAccountId, since = ${Option.when(linked)(since)},
                    load_from = ${Option.when(linked)(loadFrom)}, pending = $linked, failed = false
                WHERE id = $connectedBankAccountId""".update.run()
        )
        if (linked)
          PostgresDatabase.expectOneRow(
            sql"""UPDATE budget.bank_connections SET next_sync_at = least(next_sync_at, $nextSyncAt)
                  WHERE id = $bankConnectionId""".update.run()
          )
      }
    }

  /**
    * The transactions stay.
    */
  def delete(owner: Subject, bankConnectionId: BankConnectionId): UIO[Boolean] =
    database.connectOrDie(
      sql"DELETE FROM budget.bank_connections WHERE id = $bankConnectionId AND owner_id = $owner".update
        .run() == 1
    )

  /**
    * Makes it this connection's turn. False if it had one a moment ago, or if it needs new tokens.
    */
  def requestSync(
      owner: Subject,
      bankConnectionId: BankConnectionId,
      now: Instant
  ): UIO[Boolean] = {
    val justNow = now.minus(ShortestInterval)
    database.connectOrDie(
      sql"""UPDATE budget.bank_connections SET next_sync_at = least(next_sync_at, $now)
            WHERE id = $bankConnectionId AND owner_id = $owner AND problem IS DISTINCT FROM 'tokens_refused'
              AND (last_started_at IS NULL OR last_started_at <= $justNow)""".update.run() == 1
    )
  }

  /**
    * The next ones for this server alone, for [[ReservationTime]]. If it stops meanwhile, another
    * one takes them after that.
    */
  def reserve(limit: Int, now: Instant): UIO[List[DueBankConnection]] =
    database.transactOrDie {
      val reservedUntil = now.plus(ReservationTime)
      val reserved      =
        sql"""WITH due AS (
                SELECT c.id FROM budget.bank_connections c
                WHERE c.next_sync_at <= $now AND c.problem IS DISTINCT FROM 'tokens_refused'
                  AND (c.reserved_until IS NULL OR c.reserved_until <= $now)
                  AND EXISTS (SELECT 1 FROM budget.connected_bank_accounts a
                              WHERE a.bank_connection_id = c.id AND a.account_id IS NOT NULL)
                ORDER BY c.next_sync_at LIMIT $limit FOR NO KEY UPDATE OF c SKIP LOCKED
              )
              UPDATE budget.bank_connections c
              SET reserved_until = $reservedUntil, reservations = reservations + 1, last_started_at = $now
              FROM due WHERE c.id = due.id
              RETURNING c.id, c.reservations, c.owner_id, c.provider, c.encrypted_tokens"""
          .returning[(BankConnectionId, Int, Subject, BankProvider, Array[Byte])]
          .run()
          .toList
      if (reserved.isEmpty) Nil
      else {
        val reservedConnectionIds = reserved.map((bankConnectionId, _, _, _, _) => bankConnectionId)
        val accountsByConnection  =
          sql"""SELECT bank_connection_id, id, provider_account_id, account_id, since, load_from
              FROM budget.connected_bank_accounts
              WHERE bank_connection_id = ANY($reservedConnectionIds) AND pending AND account_id IS NOT NULL
              ORDER BY load_from, id"""
            .query[
              (
                  BankConnectionId,
                  ConnectedBankAccountId,
                  ProviderAccountId,
                  BudgetAccountId,
                  LocalDate,
                  Instant
              )
            ]
            .run()
            .toList
            .groupMap((bankConnectionId, _, _, _, _, _) => bankConnectionId)(
              (_, connectedBankAccountId, providerAccountId, budgetAccountId, since, loadFrom) =>
                DueBankAccount(
                  connectedBankAccountId,
                  providerAccountId,
                  budgetAccountId,
                  since,
                  loadFrom
                )
            )
        reserved.map((bankConnectionId, reservation, ownerId, provider, encryptedTokens) =>
          DueBankConnection(
            bankConnectionId,
            reservation,
            ownerId,
            provider,
            encryptedTokens,
            accountsByConnection.getOrElse(bankConnectionId, Nil)
          )
        )
      }
    }

  /**
    * Those of the transactions that were never loaded.
    */
  def notLoaded(
      connectedBankAccountId: ConnectedBankAccountId,
      providerTransactionIds: List[ProviderTransactionId]
  ): UIO[Set[ProviderTransactionId]] = {
    val ids: List[String] = providerTransactionIds.map(_.value)
    database.connectOrDie(
      sql"""SELECT w.id FROM unnest($ids) AS w(id)
            WHERE NOT EXISTS (SELECT 1 FROM budget.loaded_bank_transactions l
                              WHERE l.connected_bank_account_id = $connectedBankAccountId
                                AND l.provider_transaction_id = w.id)"""
        .query[ProviderTransactionId]
        .run()
        .toSet
    )
  }

  /**
    * Inserts transactions, and remembers that they were loaded, unless the user has changed the
    * link meanwhile.
    *
    * @param transactions
    *   with what the provider calls each. None for one that we can't keep, such as one over nothing
    * @return
    *   how many are new, or None when the link was changed
    */
  def record(
      owner: Subject,
      dueBankAccount: DueBankAccount,
      transactions: List[(ProviderTransactionId, Option[Transaction])],
      at: Instant
  ): UIO[Option[Int]] =
    database.transactOrDie {
      val linked =
        sql"""SELECT account_id FROM budget.connected_bank_accounts
              WHERE id = ${dueBankAccount.id} FOR NO KEY UPDATE"""
          .query[Option[BudgetAccountId]]
          .run()
          .flatten
      Option.when(linked.contains(dueBankAccount.budgetAccountId)) {
        val ids: List[String] = transactions.map((id, _) => id.value)
        val fresh             =
          sql"""INSERT INTO budget.loaded_bank_transactions (connected_bank_account_id, provider_transaction_id)
                SELECT ${dueBankAccount.id}, unnest($ids) ON CONFLICT DO NOTHING
                RETURNING provider_transaction_id""".returning[ProviderTransactionId].run().toSet
        val freshTransactions =
          transactions.collect { case (id, Some(transaction)) if fresh(id) => transaction }
        ImportRepository
          .record(
            ImportId.assume(UUID.randomUUID()),
            owner,
            dueBankAccount.budgetAccountId,
            freshTransactions.size,
            freshTransactions,
            at
          )
          .fold(0)(_.imported)
      }
    }

  /**
    * @param loadFrom
    *   where the next request begins
    * @param complete
    *   whether this round is done with the account
    */
  def recordLoaded(
      dueBankAccount: DueBankAccount,
      loadFrom: Instant,
      complete: Boolean
  ): UIO[Unit] =
    database
      .connectOrDie(
        // Not when the user has linked it anew meanwhile
        sql"""UPDATE budget.connected_bank_accounts SET load_from = $loadFrom, pending = ${!complete}, failed = false
              WHERE id = ${dueBankAccount.id} AND account_id = ${dueBankAccount.budgetAccountId}
                AND load_from = ${dueBankAccount.loadFrom}""".update.run()
      )
      .unit

  /**
    * Leaves an account that could not be loaded out of the rest of this round, so that one that
    * always fails doesn't hold up the others. The next round tries it again.
    */
  def recordFailed(dueBankAccount: DueBankAccount): UIO[Unit] =
    database
      .connectOrDie(
        // Not when the user has linked it anew meanwhile
        sql"""UPDATE budget.connected_bank_accounts SET pending = false, failed = true
              WHERE id = ${dueBankAccount.id} AND account_id = ${dueBankAccount.budgetAccountId}
                AND load_from = ${dueBankAccount.loadFrom}""".update.run()
      )
      .unit

  /**
    * Ends the reservation after a part was loaded. When accounts are left in this round, the next
    * part follows after `pause`.
    */
  def endStep(
      dueBankConnection: DueBankConnection,
      problem: Option[BankConnectionProblem],
      problemDetail: Option[String],
      pause: Duration,
      now: Instant
  ): UIO[Unit] =
    withReservation(dueBankConnection, problem, now) {
      val bankConnectionId   = dueBankConnection.id
      val hasPendingAccounts = isLeft(bankConnectionId)
      if (!hasPendingAccounts) startRound(bankConnectionId)
      val failed =
        sql"""SELECT EXISTS (SELECT 1 FROM budget.connected_bank_accounts
                             WHERE bank_connection_id = $bankConnectionId AND failed AND account_id IS NOT NULL)"""
          .query[Boolean]
          .run()
          .contains(true)
      // The problem can be that of an account that is still pending, or that failed earlier in this round
      val keepsProblem = hasPendingAccounts || failed
      val nextSyncAt   = now.plus(if (hasPendingAccounts) pause else Interval)
      val syncedAt     = Option.unless(keepsProblem)(now)
      sql"""UPDATE budget.bank_connections
            SET reserved_until = NULL, refusals = 0, next_sync_at = $nextSyncAt,
                synced_at = coalesce($syncedAt, synced_at),
                problem = CASE WHEN $keepsProblem THEN coalesce($problem, problem) ELSE $problem END,
                problem_detail = CASE WHEN $keepsProblem AND $problem::text IS NULL THEN problem_detail
                                      ELSE $problemDetail END
            WHERE id = $bankConnectionId""".update.run()
    }

  /**
    * Ends the reservation after nothing could be loaded. The round goes on at `nextSyncAt`.
    */
  def postpone(
      dueBankConnection: DueBankConnection,
      problem: BankConnectionProblem,
      problemDetail: Option[String],
      nextSyncAt: Instant,
      now: Instant
  ): UIO[Unit] =
    withReservation(dueBankConnection, Some(problem), now) {
      if (!isLeft(dueBankConnection.id)) startRound(dueBankConnection.id)
      sql"""UPDATE budget.bank_connections
            SET reserved_until = NULL, problem = $problem, problem_detail = $problemDetail,
                next_sync_at = $nextSyncAt
            WHERE id = ${dueBankConnection.id}""".update.run()
    }

  /**
    * The provider didn't take the tokens. After [[MaxRefusals]] in a row the connection waits for
    * new ones; providers are sometimes wrong once.
    */
  def recordRefusal(
      dueBankConnection: DueBankConnection,
      nextSyncAt: Instant,
      now: Instant
  ): UIO[Unit] =
    database.transactOrDie {
      val refusals =
        sql"""UPDATE budget.bank_connections
              SET refusals = refusals + 1, reserved_until = NULL, next_sync_at = $nextSyncAt
              WHERE id = ${dueBankConnection.id} AND reservations = ${dueBankConnection.reservation}
              RETURNING refusals""".returning[Int].run().sum
      if (refusals >= MaxRefusals) {
        PostgresDatabase.expectOneRow(
          sql"""UPDATE budget.bank_connections SET problem = 'tokens_refused', problem_detail = NULL
                WHERE id = ${dueBankConnection.id}""".update.run()
        )
        val _ = NotificationRepository.add(
          List(notification(dueBankConnection, BankConnectionProblem.TokensRefused, now)),
          now
        )
      }
    }

  /**
    * Only while no other server has reserved it since. Tells the user about a problem that is new
    * and that they can do something about.
    */
  private def withReservation(
      dueBankConnection: DueBankConnection,
      problem: Option[BankConnectionProblem],
      now: Instant
  )(update: DbTx ?=> Int): UIO[Unit] =
    database.transactOrDie {
      val previous =
        sql"""SELECT problem FROM budget.bank_connections
              WHERE id = ${dueBankConnection.id} AND reservations = ${dueBankConnection.reservation}
              FOR NO KEY UPDATE""".query[Option[BankConnectionProblem]].run().headOption
      previous.foreach { previousProblem =>
        PostgresDatabase.expectOneRow(update)
        problem
          .filter(found =>
            found != BankConnectionProblem.Unavailable && !previousProblem.contains(found)
          )
          .foreach { found =>
            val _ =
              NotificationRepository.add(List(notification(dueBankConnection, found, now)), now)
          }
      }
    }

  /**
    * Whether this round still has to load an account.
    */
  private def isLeft(id: BankConnectionId)(using DbTx): Boolean =
    sql"""SELECT EXISTS (SELECT 1 FROM budget.connected_bank_accounts
                         WHERE bank_connection_id = $id AND pending AND account_id IS NOT NULL)"""
      .query[Boolean]
      .run()
      .contains(true)

  private def startRound(id: BankConnectionId)(using DbTx): Unit = {
    val _ =
      sql"""UPDATE budget.connected_bank_accounts SET pending = true
            WHERE bank_connection_id = $id AND account_id IS NOT NULL""".update.run()
  }

}

object BankConnectionRepository {

  private val MaxConnections = 10
  private val MaxAccounts    = 100
  private val MaxRefusals    = 2

  /**
    * More than one part of the slowest provider takes.
    */
  private val ReservationTime = 15.minutes

  /**
    * How often everything is loaded.
    */
  val Interval: Duration = 12.hours

  // Between two that a user asks for. SimpleFIN disables tokens that ask much more than 24 times a day
  private val ShortestInterval = 1.hour

  private val ConnectionColumns = SqlLiteral(
    "id, provider, name, created_at, synced_at, next_sync_at, problem, problem_detail"
  )

  private val AccountColumns = SqlLiteral(
    "id, bank_connection_id, name, institution, currency, balance_minor, balance_at, account_id, since"
  )

  /**
    * Without what the provider says: it could be anything, and this can go out by email. At most
    * one a day for each problem.
    */
  private def notification(
      dueBankConnection: DueBankConnection,
      problem: BankConnectionProblem,
      now: Instant
  ): NewNotification = {
    val whatToDo = problem match {
      case BankConnectionProblem.TokensRefused =>
        "The provider does not accept its tokens any more. Enter new ones to go on."
      case BankConnectionProblem.BankLoginNeeded =>
        "One of your banks wants you to log in again. Do that at the provider."
      case BankConnectionProblem.StorageFull =>
        "You have stored as much as one user can. Delete something to go on."
      case BankConnectionProblem.Unavailable => "The provider can't be reached."
    }
    NewNotification(
      dueBankConnection.ownerId,
      NotificationKind.BankConnection,
      "A bank connection needs you",
      Some(whatToDo),
      Some(dueBankConnection.id.value),
      s"bank_connection:${dueBankConnection.id.value}:${problem.key}:${now.atZone(ZoneOffset.UTC).toLocalDate}"
    )
  }

  val layer: URLayer[PostgresDatabase, BankConnectionRepository] =
    ZLayer.derive[BankConnectionRepository]

}
