package moneystack.repository

import java.time.{Instant, ZoneOffset}
import java.util.UUID

import zio.*

import com.augustnagro.magnum.*
import moneystack.model.{Title, UserDeletion}
import moneystack.model.budget.{BudgetAccountId, SharedBudgetAccount}
import moneystack.model.error.UserDeletionError
import moneystack.model.notification.{NewNotification, NotificationKind}
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import moneystack.repository.notification.NotificationRepository
import resourceserver.model.jose.Subject

/**
  * Deletes everything that belongs to one user. Not the books: they are the company's.
  */
final class UserDeletionRepository(database: UserDatabase) {

  import UserDeletionRepository.*

  /**
    * Nothing changes when the user has asked before.
    *
    * @param endSharing
    *   false refuses it while others can see accounts of the user
    * @param firstStepAt
    *   when it may begin
    */
  def request(
      user: Subject,
      endSharing: Boolean,
      now: Instant,
      firstStepAt: Instant
  ): IO[UserDeletionError, UserDeletion] =
    database.requestDeletion(user) {
      requested(user).headOption match {
        case Some(userDeletion) => Right(userDeletion)
        case None               =>
          val shared = if (endSharing) Nil else sharedBudgetAccounts(user)
          if (shared.isEmpty) Right(addRequest(user, now, firstStepAt))
          else Left(UserDeletionError.AccountsAreShared(shared))
      }
    }

  private def addRequest(user: Subject, now: Instant, firstStepAt: Instant)(using
      DbTx
  ): UserDeletion = {
    val _ =
      sql"""INSERT INTO user_deletions (user_id, requested_at, next_step_at) VALUES ($user, $now, $firstStepAt)
              ON CONFLICT (user_id) DO NOTHING""".update.run()
    // Not from RETURNING, which answers nothing for a user who is there already
    requested(user).head
  }

  private def sharedBudgetAccounts(user: Subject)(using DbCon): List[SharedBudgetAccount] =
    sql"""SELECT a.id, a.name, s.user_id FROM budget.account_shares s
          JOIN budget.accounts a ON a.id = s.account_id WHERE a.owner_id = $user
          ORDER BY a.name, a.id, s.user_id LIMIT $MaxSharesListed"""
      .query[(BudgetAccountId, Title, Subject)]
      .run()
      .toList
      .groupMap((budgetAccountId, name, _) => (budgetAccountId, name))((_, _, member) => member)
      .map { case ((budgetAccountId, name), members) =>
        SharedBudgetAccount(budgetAccountId, name, members)
      }
      .toList
      .sortBy(_.budgetAccountName: String)

  def find(user: Subject): UIO[Option[UserDeletion]] =
    database.readAs(user)(requested(user).headOption)

  private def requested(user: Subject)(using DbCon): Vector[UserDeletion] =
    sql"SELECT requested_at FROM user_deletions WHERE user_id = $user"
      .query[Instant]
      .run()
      .map(UserDeletion(_))

  /**
    * Whose turn it is. No other server gets them before `until`.
    */
  def reserve(limit: Int, now: Instant, until: Instant): UIO[List[Reservation]] =
    database.transactForCleanup(
      sql"""WITH next AS (
              SELECT user_id FROM user_deletions WHERE next_step_at <= $now
              ORDER BY next_step_at LIMIT $limit FOR UPDATE SKIP LOCKED
            )
            UPDATE user_deletions d SET next_step_at = $until, reservation = gen_random_uuid() FROM next
            WHERE d.user_id = next.user_id RETURNING d.user_id, d.reservation"""
        .query[(Subject, UUID)]
        .run()
        .map(Reservation(_, _))
        .toList
    )

  /**
    * When something is left, such as a file that the storage did not delete.
    */
  def postpone(lease: Reservation, until: Instant): UIO[Unit] =
    database
      .maintainAs(lease.user)(
        sql"""UPDATE user_deletions SET next_step_at = $until, reservation = NULL
          WHERE user_id = ${lease.user} AND reservation = ${lease.id} AND next_step_at > clock_timestamp()""".update
          .run()
      )
      .unit

  /**
    * Deletes at most `limit` rows of one table, so that no statement takes long, and nobody waits
    * for its locks.
    *
    * @return
    *   false when nothing is left but the files
    */
  def deleteSome(lease: Reservation, limit: Int, now: Instant): UIO[Boolean] =
    database.maintainAs(lease.user)(owns(lease) && deleteFirst(lease.user, limit, now))

  private def deleteFirst(user: Subject, limit: Int, now: Instant)(using DbTx): Boolean =
    // First the invitations: after that nobody can get a share that we don't tell them about
    Invitations(user, limit).update.run() > 0 ||
      endShares(user, limit.min(MaxSharesEnded), now) ||
      Parts.exists(part => part(user, limit).update.run() > 0)

  /**
    * Tells the others in the same transaction, so that nobody loses an account without a word. They
    * would also lose it with the account itself, but then we no longer knew who they were.
    */
  private def endShares(user: Subject, limit: Int, now: Instant)(using DbTx): Boolean = {
    val members =
      sql"""DELETE FROM budget.account_shares WHERE ctid = ANY(ARRAY(
              SELECT s.ctid FROM budget.account_shares s JOIN budget.accounts a ON a.id = s.account_id
              WHERE a.owner_id = $user ORDER BY s.user_id LIMIT $limit))
            RETURNING user_id""".query[Subject].run()
    // Always in the same order, so that two deletions that tell the same people don't wait for each other forever
    members.distinct.sortBy(member => member: String).foreach { member =>
      val _ = UserDatabase.onBehalfOf(user, member)(
        NotificationRepository.add(List(accountsDeletedNotification(user, member, now)), now)
      )
    }
    members.nonEmpty
  }

  /**
    * Ends the deletion, if nothing was added meanwhile.
    */
  def finish(lease: Reservation, now: Instant): UIO[Boolean] =
    database.maintainAs(lease.user) {
      owns(lease) && {
        val user     = lease.user
        val hasFiles =
          sql"SELECT EXISTS (SELECT 1 FROM budget.attachments WHERE owner_id = $user)"
            .query[Boolean]
            .run()
            .contains(true)
        if (hasFiles || deleteFirst(user, 1, now)) false
        else {
          val _ =
            sql"SELECT 1 FROM (SELECT forget_storage_counters()) AS f".query[Int].run()
          val _ =
            sql"DELETE FROM request_keys WHERE user_id = $user AND accounting IS FALSE".update.run()
          // Old keys might belong to the books. Keep the duplicate protection until expiry,
          // but discard answers that might contain personal data.
          val _ =
            sql"UPDATE request_keys SET answer = NULL WHERE user_id = $user AND accounting IS NULL AND answer IS NOT NULL".update
              .run()
          sql"DELETE FROM user_deletions WHERE user_id = $user".update.run() == 1
        }
      }
    }

}

object UserDeletionRepository {

  final case class Reservation(user: Subject, id: UUID)

  // Lock the request for this batch only. A worker that wakes after its lease expires must
  // never delete data belonging to a user who has since started over.
  private[repository] def owns(lease: Reservation)(using DbTx): Boolean =
    sql"""SELECT 1 FROM user_deletions WHERE user_id = ${lease.user} AND reservation = ${lease.id}
          AND next_step_at > clock_timestamp() FOR UPDATE""".query[Int].run().nonEmpty

  private type Part = (Subject, Int) => Frag

  /**
    * Most people and accounts in the list of what is shared.
    */
  private val MaxSharesListed = 200

  // Each can be one more person to tell
  private val MaxSharesEnded = 50

  /**
    * One for all accounts, however many there were. It has no name of an account: that is text of
    * another user, and this can be sent by email.
    */
  private def accountsDeletedNotification(
      owner: Subject,
      member: Subject,
      now: Instant
  ): NewNotification =
    NewNotification(
      member,
      NotificationKind.SharedAccountsDeleted,
      "An account that was shared with you was deleted",
      Some(
        "Somebody who shared one or more accounts with you deleted all their data. You can't see those accounts any more."
      ),
      None,
      s"shared_accounts_deleted:${now.atZone(ZoneOffset.UTC).toLocalDate}:$owner"
    )

  /**
    * The rows with the user in them.
    */
  private def own(table: String, userColumn: String = "owner_id"): Part = {
    val name   = SqlLiteral(table)
    val column = SqlLiteral(userColumn)
    (user, limit) =>
      sql"DELETE FROM $name WHERE ctid = ANY(ARRAY(SELECT ctid FROM $name WHERE $column = $user LIMIT $limit))"
  }

  /**
    * The rows of the own rows of another table. They would go with it, but there can be too many of
    * them for one statement.
    */
  private def under(table: String, parentColumn: String, parents: String): Part = {
    val name   = SqlLiteral(table)
    val column = SqlLiteral(parentColumn)
    val from   = SqlLiteral(parents)
    (user, limit) =>
      sql"""DELETE FROM $name WHERE ctid = ANY(ARRAY(
              SELECT ctid FROM $name WHERE $column = ANY(ARRAY(SELECT id FROM $from WHERE owner_id = $user)) LIMIT $limit))"""
  }

  // Those of the user to others
  private val Invitations: Part =
    under("budget.account_invitations", "account_id", "budget.accounts")

  /**
    * In this order, because of the foreign keys. First what gives us access to a bank, and what
    * still sends messages. What isn't named goes with a row that is: `RowLevelSecuritySpec` and
    * `UserDeletionSpec` know all tables.
    */
  private val Parts: List[Part] = List(
    (user, limit) => sql"""DELETE FROM budget.loaded_bank_transactions WHERE ctid = ANY(ARRAY(
              SELECT l.ctid FROM budget.loaded_bank_transactions l
              JOIN budget.connected_bank_accounts b ON b.id = l.connected_bank_account_id
              JOIN budget.bank_connections c ON c.id = b.bank_connection_id
              WHERE c.owner_id = $user LIMIT $limit))""",
    own("budget.bank_connections"),
    own("portfolio.price_alerts"),
    own("budget.recurring_transactions"),
    own("budget.rejected_recurring_transactions"),
    // What others shared with this user
    own("budget.account_shares", "user_id"),
    own("budget.account_invitations", "user_id"),
    own("budget.transaction_templates"),
    own("budget.budgets"),
    own("budget.rules"),
    own("budget.transfer_rejections"),
    own("budget.transaction_trash"),
    under("budget.import_transactions", "import_id", "budget.imports"),
    own("budget.imports"),
    own("budget.transactions"),
    own("budget.accounts"),
    own("budget.objectives"),
    own("budget.payees"),
    own("budget.tags"),
    // A category that others are in comes after them
    (user, limit) =>
      sql"""DELETE FROM budget.categories WHERE ctid = ANY(ARRAY(
              SELECT c.ctid FROM budget.categories c WHERE c.owner_id = $user
                AND NOT EXISTS (SELECT 1 FROM budget.categories inner_category WHERE inner_category.parent_id = c.id)
              LIMIT $limit))""",
    under("portfolio.activities", "account_id", "portfolio.accounts"),
    under("portfolio.balance_snapshots", "account_id", "portfolio.accounts"),
    own("portfolio.goals"),
    own("portfolio.contribution_limits"),
    own("portfolio.accounts"),
    own("portfolio.allocation_targets"),
    under("portfolio.loan_payments", "liability_id", "portfolio.liabilities"),
    under("portfolio.liability_statements", "liability_id", "portfolio.liabilities"),
    own("portfolio.liabilities"),
    under("portfolio.alt_valuations", "asset_id", "portfolio.alt_assets"),
    own("portfolio.alt_assets"),
    under("portfolio.venture_events", "deal_id", "portfolio.venture_deals"),
    own("portfolio.venture_deals"),
    own("portfolio.venture_platforms"),
    own("portfolio.watchlist"),
    own("portfolio.asset_authors"),
    (user, limit) =>
      sql"""DELETE FROM portfolio.quotes WHERE ctid = ANY(ARRAY(
              SELECT q.ctid FROM portfolio.quotes q JOIN portfolio.own_assets o ON o.asset_id = q.asset_id
              WHERE o.owner_id = $user LIMIT $limit))""",
    // Their own ones only, and with each its row in own_assets
    (user, limit) => sql"""DELETE FROM portfolio.assets WHERE id = ANY(ARRAY(
              SELECT asset_id FROM portfolio.own_assets WHERE owner_id = $user LIMIT $limit))""",
    own("notification.notifications", "user_id"),
    own("notification.push_subscriptions", "user_id"),
    own("notification.email_addresses", "user_id"),
    own("notification.preferences", "user_id")
  )

  val layer: URLayer[UserDatabase, UserDeletionRepository] = ZLayer.derive[UserDeletionRepository]

}
