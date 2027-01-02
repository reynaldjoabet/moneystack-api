package moneystack.repository.budget

import java.time.ZoneOffset

import zio.*

import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.notification.{NewNotification, NotificationKind}
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import moneystack.repository.notification.NotificationRepository
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Accounts and their read-only shares.
  */
final class BudgetAccountRepository(database: UserDatabase) {

  private val Columns = SqlLiteral(
    "id, owner_id, name, kind, currency, opening_balance_minor, archived, created_at"
  )

  private val BudgetAccountColumns =
    SqlLiteral("a.id, a.owner_id, a.name, a.kind, a.currency, a.opening_balance_minor, a.archived, a.created_at")

  def create(budgetAccount: BudgetAccount): UIO[BudgetAccount] =
    database.transactAs(budgetAccount.ownerId)(
      sql"INSERT INTO budget.accounts ($Columns) VALUES ($budgetAccount) RETURNING $Columns"
        .returning[BudgetAccount]
        .run()
        .head
    )

  def owned(owner: Subject): UIO[List[BudgetAccount]] = database.readAs(owner)(findOwned(owner))

  /**
    * Accounts other users shared with `user`.
    */
  def sharedWith(user: Subject): UIO[List[BudgetAccount]] =
    database.readAs(user)(findSharedWith(user))

  /**
    * Those of `user`, and then those shared with them. In one transaction, because nearly every
    * page of the budget starts with it.
    */
  def visibleTo(user: Subject): UIO[List[BudgetAccount]] =
    database.readAs(user)(findOwned(user) ++ findSharedWith(user))

  private def findOwned(owner: Subject)(using DbCon): List[BudgetAccount] =
    sql"SELECT $Columns FROM budget.accounts WHERE owner_id = $owner ORDER BY archived, name"
      .query[BudgetAccount]
      .run()
      .toList

  private def findSharedWith(user: Subject)(using DbCon): List[BudgetAccount] =
    sql"""SELECT $BudgetAccountColumns FROM budget.accounts a JOIN budget.account_shares s ON s.account_id = a.id
          WHERE s.user_id = $user ORDER BY a.name""".query[BudgetAccount].run().toList

  /**
    * The accounts that became part of this one.
    */
  def mergedInto(user: Subject, budgetAccountId: BudgetAccountId): UIO[List[BudgetAccountId]] =
    database.readAs(user)(
      sql"SELECT merged_id FROM budget.merged_accounts WHERE account_id = $budgetAccountId ORDER BY merged_id LIMIT ${MergeRepository.MaxMerged}"
        .query[BudgetAccountId]
        .run()
        .toList
    )

  def setArchived(
      owner: Subject,
      budgetAccountId: BudgetAccountId,
      archived: Boolean
  ): UIO[Option[BudgetAccount]] =
    database.transactAs(owner)(
      sql"UPDATE budget.accounts SET archived = $archived WHERE id = $budgetAccountId AND owner_id = $owner RETURNING $Columns"
        .returning[BudgetAccount]
        .run()
        .headOption
    )

  /**
    * Offers an account of `owner` to a user. Nothing changes for one who has it already. False when
    * there are too many: otherwise somebody could fill the list of a stranger, who then can't find
    * the invitations that they wait for.
    */
  def invite(owner: Subject, budgetAccountShare: BudgetAccountShare): UIO[Boolean] =
    database.transactAs(owner) {
      // Of two requests of one owner, the second one waits and then counts the invitation of the first
      val _ =
        sql"SELECT id FROM budget.accounts WHERE owner_id = $owner ORDER BY id FOR NO KEY UPDATE"
          .query[BudgetAccountId]
          .run()
      val allowed =
        sql"""SELECT (SELECT count(*) FROM budget.account_invitations i JOIN budget.accounts a ON a.id = i.account_id
                      WHERE a.owner_id = $owner AND i.user_id = ${budgetAccountShare.userId} AND i.account_id <> ${budgetAccountShare.budgetAccountId})
                       < ${BudgetAccountRepository.MaxOffers}
                 AND (SELECT count(*) FROM (SELECT user_id FROM budget.account_invitations WHERE account_id = ${budgetAccountShare.budgetAccountId}
                                            UNION SELECT user_id FROM budget.account_shares WHERE account_id = ${budgetAccountShare.budgetAccountId}) AS people
                      WHERE user_id <> ${budgetAccountShare.userId}) < ${BudgetAccountRepository.MaxPeople}"""
          .query[Boolean]
          .run()
          .contains(true)
      if (allowed) {
        val added = sql"""INSERT INTO budget.account_invitations (account_id, user_id, created_at)
              SELECT ${budgetAccountShare.budgetAccountId}, ${budgetAccountShare.userId}, ${budgetAccountShare.createdAt}
              WHERE NOT EXISTS (SELECT 1 FROM budget.account_shares
                                WHERE account_id = ${budgetAccountShare.budgetAccountId} AND user_id = ${budgetAccountShare.userId})
              ON CONFLICT (account_id, user_id) DO NOTHING""".update.run()
        if (added == 1) {
          val _ = UserDatabase.onBehalfOf(owner, budgetAccountShare.userId)(
            NotificationRepository.add(
              List(BudgetAccountRepository.invitationNotification(owner, budgetAccountShare)),
              budgetAccountShare.createdAt
            )
          )
        }
      }
      allowed
    }

  /**
    * The newest accounts that are offered to `user`.
    */
  def invitations(user: Subject): UIO[List[BudgetAccountInvitation]] =
    database.readAs(user)(
      sql"""SELECT a.id, a.name, a.owner_id, i.created_at FROM budget.account_invitations i
            JOIN budget.accounts a ON a.id = i.account_id WHERE i.user_id = $user
            ORDER BY i.created_at DESC, a.id LIMIT ${BudgetAccountRepository.InvitationLimit}"""
        .query[BudgetAccountInvitation]
        .run()
        .toList
    )

  /**
    * Turns the invitation into a share. Refused, and the invitation stays, when the user has too
    * many: reports read the categories of everybody who shares something with them.
    */
  def accept(budgetAccountShare: BudgetAccountShare): UIO[Either[BudgetError, Unit]] =
    database
      .transactOrRollbackAs(budgetAccountShare.userId) {
        // One at a time for each user, or several at once would each find room for themselves
        val _ =
          sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('account_shares:' || ${budgetAccountShare.userId}, 0))) AS l"
            .query[Int]
            .run()
        // Locked, so that the owner who takes it back at the same moment waits, and then finds the share
        val invited =
          sql"""SELECT account_id FROM budget.account_invitations
                WHERE account_id = ${budgetAccountShare.budgetAccountId} AND user_id = ${budgetAccountShare.userId} FOR UPDATE"""
            .query[BudgetAccountId]
            .run()
            .nonEmpty
        val others =
          sql"SELECT count(*) FROM budget.account_shares WHERE user_id = ${budgetAccountShare.userId} AND account_id <> ${budgetAccountShare.budgetAccountId}"
            .query[Long]
            .run()
            .sum
        if (!invited) Left(BudgetError.BudgetAccountNotFound(budgetAccountShare.budgetAccountId))
        else if (others >= BudgetAccountRepository.MaxShared)
          Left(BudgetError.TooManySharedBudgetAccounts)
        else {
          // Before the invitation goes: PostgreSQL lets nobody give themselves a share without one
          val _ =
            sql"""INSERT INTO budget.account_shares (account_id, user_id, created_at) VALUES ($budgetAccountShare)
                ON CONFLICT (account_id, user_id) DO NOTHING""".update.run()
          val _ =
            sql"DELETE FROM budget.account_invitations WHERE account_id = ${budgetAccountShare.budgetAccountId} AND user_id = ${budgetAccountShare.userId}".update
              .run()
          Right(())
        }
      }
      .either

  /**
    * Ends the share or the invitation of `member`, for the owner or for `member`. False if there
    * was neither.
    */
  def unshare(user: Subject, budgetAccountId: BudgetAccountId, member: Subject): UIO[Boolean] =
    database.transactAs(user) {
      // In this order: it waits for someone who is accepting, and then finds the new share
      val invitations =
        sql"DELETE FROM budget.account_invitations WHERE account_id = $budgetAccountId AND user_id = $member".update
          .run()
      val shares =
        sql"DELETE FROM budget.account_shares WHERE account_id = $budgetAccountId AND user_id = $member".update
          .run()
      invitations + shares > 0
    }

  def shares(owner: Subject): UIO[List[BudgetAccountShare]] =
    database.readAs(owner)(
      sql"""SELECT s.account_id, s.user_id, s.created_at FROM budget.account_shares s
            JOIN budget.accounts a ON a.id = s.account_id WHERE a.owner_id = $owner ORDER BY s.created_at"""
        .query[BudgetAccountShare]
        .run()
        .toList
    )

}

object BudgetAccountRepository {

  /**
    * Without the name of the account: its owner could write anything there, and we would send it to
    * a stranger by email. One for each owner and day is enough.
    */
  private def invitationNotification(
      owner: Subject,
      budgetAccountShare: BudgetAccountShare
  ): NewNotification = {
    val day = budgetAccountShare.createdAt.atZone(ZoneOffset.UTC).toLocalDate
    NewNotification(
      budgetAccountShare.userId,
      NotificationKind.Invitation,
      "Somebody wants to share an account with you",
      Some("You can see who it is, and accept or decline, in the list of your invitations."),
      Some(budgetAccountShare.budgetAccountId.value),
      s"invitation:$day:$owner"
    )
  }

  /**
    * Most invitations listed.
    */
  val InvitationLimit = 100

  /**
    * Most accounts that one owner offers to the same user at the same time.
    */
  val MaxOffers = 5

  /**
    * Most people an account is offered to or shared with.
    */
  val MaxPeople = 20

  /**
    * Most accounts of others that one user sees.
    */
  val MaxShared = 50

  val layer: URLayer[UserDatabase, BudgetAccountRepository] =
    ZLayer.derive[BudgetAccountRepository]

}
