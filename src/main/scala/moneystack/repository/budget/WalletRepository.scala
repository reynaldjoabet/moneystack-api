package moneystack.repository.budget

import zio.*

import moneystack.model.budget.*
import moneystack.repository.budget.BudgetColumnCodecs.given
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Wallets and their read-only shares.
  */
final class WalletRepository(database: CommonDatabase) {

  private val Columns = SqlLiteral(
    "id, owner_id, name, kind, currency, opening_balance_minor, archived, created_at"
  )

  private val WalletColumns =
    SqlLiteral("w.id, w.owner_id, w.name, w.kind, w.currency, w.opening_balance_minor, w.archived, w.created_at")

  def create(wallet: Wallet): UIO[Wallet] =
    database.connect(
      sql"INSERT INTO budget.wallets ($Columns) VALUES ($wallet) RETURNING $Columns"
        .returning[Wallet]
        .run()
        .head
    )

  def owned(owner: Subject): UIO[List[Wallet]] =
    database.connect(
      sql"SELECT $Columns FROM budget.wallets WHERE owner_id = $owner ORDER BY archived, name"
        .query[Wallet]
        .run()
        .toList
    )

  /**
    * Wallets other users shared with `user`.
    */
  def sharedWith(user: Subject): UIO[List[Wallet]] =
    database.connect(
      sql"""SELECT $WalletColumns FROM budget.wallets w JOIN budget.wallet_shares s ON s.wallet_id = w.id
            WHERE s.user_id = $user ORDER BY w.name""".query[Wallet].run().toList
    )

  def setArchived(owner: Subject, walletId: WalletId, archived: Boolean): UIO[Option[Wallet]] =
    database.connect(
      sql"UPDATE budget.wallets SET archived = $archived WHERE id = $walletId AND owner_id = $owner RETURNING $Columns"
        .returning[Wallet]
        .run()
        .headOption
    )

  /**
    * Offers a wallet of `owner` to a user. Nothing changes for one who has it already. False when
    * there are too many: otherwise somebody could fill the list of a stranger, who then can't find
    * the invitations that they wait for.
    */
  def invite(owner: Subject, walletShare: WalletShare): UIO[Boolean] =
    database.transact {
      // Of two requests of one owner, the second one waits and then counts the invitation of the first
      val _ =
        sql"SELECT id FROM budget.wallets WHERE owner_id = $owner ORDER BY id FOR NO KEY UPDATE"
          .query[WalletId]
          .run()
      val allowed =
        sql"""SELECT (SELECT count(*) FROM budget.wallet_invitations i JOIN budget.wallets w ON w.id = i.wallet_id
                      WHERE w.owner_id = $owner AND i.user_id = ${walletShare.userId} AND i.wallet_id <> ${walletShare.walletId})
                       < ${WalletRepository.MaxOffers}
                 AND (SELECT count(*) FROM (SELECT user_id FROM budget.wallet_invitations WHERE wallet_id = ${walletShare.walletId}
                                            UNION SELECT user_id FROM budget.wallet_shares WHERE wallet_id = ${walletShare.walletId}) AS people
                      WHERE user_id <> ${walletShare.userId}) < ${WalletRepository.MaxPeople}"""
          .query[Boolean]
          .run()
          .contains(true)
      if (allowed) {
        val _ = sql"""INSERT INTO budget.wallet_invitations (wallet_id, user_id, created_at)
              SELECT ${walletShare.walletId}, ${walletShare.userId}, ${walletShare.createdAt}
              WHERE NOT EXISTS (SELECT 1 FROM budget.wallet_shares
                                WHERE wallet_id = ${walletShare.walletId} AND user_id = ${walletShare.userId})
              ON CONFLICT (wallet_id, user_id) DO NOTHING""".update.run()
      }
      allowed
    }

  /**
    * The newest wallets that are offered to `user`.
    */
  def invitations(user: Subject): UIO[List[WalletInvitation]] =
    database.connect(
      sql"""SELECT w.id, w.name, w.owner_id, i.created_at FROM budget.wallet_invitations i
            JOIN budget.wallets w ON w.id = i.wallet_id WHERE i.user_id = $user
            ORDER BY i.created_at DESC, w.id LIMIT ${WalletRepository.InvitationLimit}"""
        .query[WalletInvitation]
        .run()
        .toList
    )

  /**
    * Turns the invitation into a share. Refused, and the invitation stays, when the user has too
    * many: reports read the categories of everybody who shares something with them.
    */
  def accept(walletShare: WalletShare): UIO[Either[BudgetError, Unit]] =
    database.transactOrRollback {
      // One at a time for each user, or several at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('wallet_shares:' || ${walletShare.userId}, 0))) AS l"
          .query[Int]
          .run()
      val invited =
        sql"DELETE FROM budget.wallet_invitations WHERE wallet_id = ${walletShare.walletId} AND user_id = ${walletShare.userId}".update
          .run() > 0
      val others =
        sql"SELECT count(*) FROM budget.wallet_shares WHERE user_id = ${walletShare.userId} AND wallet_id <> ${walletShare.walletId}"
          .query[Long]
          .run()
          .sum
      if (!invited) Left(BudgetError.WalletNotFound(walletShare.walletId))
      else if (others >= WalletRepository.MaxShared) Left(BudgetError.TooManySharedWallets)
      else {
        val _ =
          sql"""INSERT INTO budget.wallet_shares (wallet_id, user_id, created_at) VALUES ($walletShare)
                ON CONFLICT (wallet_id, user_id) DO NOTHING""".update.run()
        Right(())
      }
    }.either

  /**
    * Ends the share or the invitation. False if there was neither.
    */
  def unshare(walletId: WalletId, user: Subject): UIO[Boolean] =
    database.transact {
      // In this order: it waits for someone who is accepting, and then finds the new share
      val invitations =
        sql"DELETE FROM budget.wallet_invitations WHERE wallet_id = $walletId AND user_id = $user".update
          .run()
      val shares =
        sql"DELETE FROM budget.wallet_shares WHERE wallet_id = $walletId AND user_id = $user".update
          .run()
      invitations + shares > 0
    }

  def shares(owner: Subject): UIO[List[WalletShare]] =
    database.connect(
      sql"""SELECT s.wallet_id, s.user_id, s.created_at FROM budget.wallet_shares s
            JOIN budget.wallets w ON w.id = s.wallet_id WHERE w.owner_id = $owner ORDER BY s.created_at"""
        .query[WalletShare]
        .run()
        .toList
    )

}

object WalletRepository {

  /**
    * Most invitations listed.
    */
  val InvitationLimit = 100

  /**
    * Most wallets that one owner offers to the same user at the same time.
    */
  val MaxOffers = 5

  /**
    * Most people a wallet is offered to or shared with.
    */
  val MaxPeople = 20

  /**
    * Most wallets of others that one user sees.
    */
  val MaxShared = 50

  val layer: URLayer[CommonDatabase, WalletRepository] = ZLayer.derive[WalletRepository]

}
