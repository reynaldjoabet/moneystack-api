package moneystack.repository.budget

import java.time.Instant

import zio.*

import moneystack.model.budget.*
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * What is known of the files of transactions. The files themselves are in an
  * [[moneystack.attachments.AttachmentStorage]].
  */
final class AttachmentRepository(database: PostgresDatabase) {

  import AttachmentRepository.*

  /**
    * Whether the transaction is in an account of the user, who can then add and delete files.
    */
  def canChange(user: Subject, transactionId: TransactionId): UIO[Boolean] =
    database.connectOrDie(
      sql"""SELECT EXISTS (SELECT 1 FROM budget.transactions t JOIN budget.accounts a ON a.id = t.account_id
                           WHERE t.id = $transactionId AND t.owner_id = $user AND a.owner_id = $user)"""
        .query[Boolean]
        .run()
        .contains(true)
    )

  /**
    * Keeps a place for a file before it is stored, and answers it as it was saved. None when there
    * is no place.
    */
  def reserve(
      owner: Subject,
      attachment: Attachment,
      maxPerTransaction: Int,
      maxBytes: Long
  ): UIO[Option[Attachment]] =
    database.transactOrDie {
      // One at a time for each user, or several requests at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('attachments:' || $owner, 0))) AS l"
          .query[Int]
          .run()
      sql"""INSERT INTO budget.attachments (owner_id, $Columns)
            SELECT $owner, $attachment
            WHERE (SELECT count(*) FROM budget.attachments
                   WHERE transaction_id = ${attachment.transactionId} AND deleted_at IS NULL) < $maxPerTransaction
              AND (SELECT coalesce(sum(size_bytes), 0) FROM budget.attachments
                   WHERE owner_id = $owner) + ${attachment.sizeBytes} <= $maxBytes
            RETURNING $Columns""".returning[Attachment].run().headOption
    }

  /**
    * False when it was deleted meanwhile.
    */
  def markStored(attachmentId: AttachmentId, at: Instant): UIO[Boolean] =
    database.connectOrDie(
      sql"UPDATE budget.attachments SET stored_at = $at WHERE id = $attachmentId AND deleted_at IS NULL".update
        .run() == 1
    )

  /**
    * Those of the transactions that `user` can see, the oldest first.
    */
  def list(user: Subject, transactionIds: List[TransactionId]): UIO[List[Attachment]] =
    database.connectOrDie(
      sql"""SELECT $QualifiedColumns FROM budget.attachments f JOIN budget.transactions t ON t.id = f.transaction_id
            WHERE f.transaction_id = ANY($transactionIds) AND f.stored_at IS NOT NULL AND f.deleted_at IS NULL
              AND ${isSeenBy(user)}
            ORDER BY f.created_at, f.id""".query[Attachment].run().toList
    )

  def find(user: Subject, attachmentId: AttachmentId): UIO[Option[Attachment]] =
    database.connectOrDie(
      sql"""SELECT $QualifiedColumns FROM budget.attachments f JOIN budget.transactions t ON t.id = f.transaction_id
            WHERE f.id = $attachmentId AND f.stored_at IS NOT NULL AND f.deleted_at IS NULL
              AND ${isSeenBy(user)}""".query[Attachment].run().headOption
    )

  /**
    * For the user it is gone. The row stays until [[remove]].
    */
  def markDeleted(owner: Subject, attachmentId: AttachmentId, at: Instant): UIO[Boolean] =
    database.connectOrDie(
      sql"""UPDATE budget.attachments SET deleted_at = $at
            WHERE id = $attachmentId AND owner_id = $owner AND deleted_at IS NULL""".update
        .run() == 1
    )

  /**
    * After the file is gone.
    */
  def remove(attachmentId: AttachmentId): UIO[Unit] =
    database
      .connectOrDie(
        sql"DELETE FROM budget.attachments WHERE id = $attachmentId AND deleted_at IS NOT NULL".update
          .run()
      )
      .unit

  /**
    * Those that nobody needs any more: they were deleted, their upload broke off, or their
    * transaction is neither there nor in the trash. All of them count as deleted from now on.
    *
    * @param before
    *   an upload that began later can still be going on
    */
  def abandoned(before: Instant, limit: Int, now: Instant): UIO[List[AttachmentId]] =
    database.connectOrDie(
      sql"""UPDATE budget.attachments SET deleted_at = coalesce(deleted_at, $now) WHERE id IN (
              SELECT f.id FROM budget.attachments f WHERE f.deleted_at IS NOT NULL
                OR (f.created_at < $before AND (f.stored_at IS NULL OR
                     (NOT EXISTS (SELECT 1 FROM budget.transactions t WHERE t.id = f.transaction_id)
                      AND NOT EXISTS (SELECT 1 FROM budget.transaction_trash d WHERE d.id = f.transaction_id))))
              ORDER BY f.created_at LIMIT $limit)
            RETURNING id""".query[AttachmentId].run().toList
    )

}

object AttachmentRepository {

  private val Columns =
    SqlLiteral("id, transaction_id, file_name, media_type, size_bytes, created_at")

  private val QualifiedColumns =
    SqlLiteral(
      "f.id, f.transaction_id, f.file_name, f.media_type, f.size_bytes, f.created_at"
    )

  /**
    * As for notes: of a transfer, only who sees both accounts sees the files.
    */
  private def isSeenBy(user: Subject): Frag =
    sql"""NOT EXISTS (
            SELECT 1 FROM unnest(ARRAY[t.account_id, t.to_account_id]) AS part(account_id)
            WHERE part.account_id IS NOT NULL
              AND NOT EXISTS (SELECT 1 FROM budget.accounts a WHERE a.id = part.account_id AND a.owner_id = $user)
              AND NOT EXISTS (SELECT 1 FROM budget.account_shares s WHERE s.account_id = part.account_id AND s.user_id = $user))"""

  val layer: URLayer[PostgresDatabase, AttachmentRepository] = ZLayer.derive[AttachmentRepository]

}
