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

  private val Cols = SqlLiteral(
    "id, owner_id, name, kind, currency, opening_balance_minor, archived, created_at"
  )

  private val WCols =
    SqlLiteral("w.id, w.owner_id, w.name, w.kind, w.currency, w.opening_balance_minor, w.archived, w.created_at")

  def create(w: Wallet): UIO[Wallet] =
    database.run(
      sql"INSERT INTO budget.wallets ($Cols) VALUES ($w) RETURNING $Cols"
        .returning[Wallet]
        .run()
        .head
    )

  def owned(owner: Subject): UIO[List[Wallet]] =
    database.run(
      sql"SELECT $Cols FROM budget.wallets WHERE owner_id = $owner ORDER BY archived, name"
        .query[Wallet]
        .run()
        .toList
    )

  /**
    * Wallets other users shared with `user`.
    */
  def sharedWith(user: Subject): UIO[List[Wallet]] =
    database.run(
      sql"""SELECT $WCols FROM budget.wallets w JOIN budget.wallet_shares s ON s.wallet_id = w.id
            WHERE s.user_id = $user ORDER BY w.name""".query[Wallet].run().toList
    )

  def setArchived(owner: Subject, id: WalletId, archived: Boolean): UIO[Option[Wallet]] =
    database.run(
      sql"UPDATE budget.wallets SET archived = $archived WHERE id = $id AND owner_id = $owner RETURNING $Cols"
        .returning[Wallet]
        .run()
        .headOption
    )

  /**
    * Offers the wallet to a user. Nothing changes for one who has it already.
    */
  def invite(s: WalletShare): UIO[Unit] =
    database
      .run(
        sql"""INSERT INTO budget.wallet_invitations (wallet_id, user_id, created_at)
              SELECT ${s.walletId}, ${s.userId}, ${s.createdAt}
              WHERE NOT EXISTS (SELECT 1 FROM budget.wallet_shares
                                WHERE wallet_id = ${s.walletId} AND user_id = ${s.userId})
              ON CONFLICT (wallet_id, user_id) DO NOTHING""".update.run()
      )
      .unit

  /**
    * The newest wallets that are offered to `user`.
    */
  def invitations(user: Subject): UIO[List[WalletInvitation]] =
    database.run(
      sql"""SELECT w.id, w.name, w.owner_id, i.created_at FROM budget.wallet_invitations i
            JOIN budget.wallets w ON w.id = i.wallet_id WHERE i.user_id = $user
            ORDER BY i.created_at DESC, w.id LIMIT ${WalletRepository.InvitationLimit}"""
        .query[WalletInvitation]
        .run()
        .toList
    )

  /**
    * Turns the invitation into a share. False if there is none.
    */
  def accept(s: WalletShare): UIO[Boolean] =
    database.runInTransaction {
      val invited =
        sql"DELETE FROM budget.wallet_invitations WHERE wallet_id = ${s.walletId} AND user_id = ${s.userId}".update
          .run() > 0
      if (invited) {
        val _ =
          sql"""INSERT INTO budget.wallet_shares (wallet_id, user_id, created_at) VALUES ($s)
                ON CONFLICT (wallet_id, user_id) DO NOTHING""".update.run()
      }
      invited
    }

  /**
    * Ends the share or the invitation. False if there was neither.
    */
  def unshare(walletId: WalletId, user: Subject): UIO[Boolean] =
    database.runInTransaction {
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
    database.run(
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

  val layer: URLayer[CommonDatabase, WalletRepository] = ZLayer.derive[WalletRepository]

}
