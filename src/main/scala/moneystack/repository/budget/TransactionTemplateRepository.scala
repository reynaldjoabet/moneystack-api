package moneystack.repository.budget

import zio.*

import moneystack.model.budget.*
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

final class TransactionTemplateRepository(database: UserDatabase) {

  private val Columns = SqlLiteral(
    "id, owner_id, name, account_id, kind, amount_minor, title, note, category_id, payee_id, tags, to_account_id, created_at"
  )

  /**
    * `None` when the owner has another one of that name, or as many as they can have.
    */
  def create(transactionTemplate: TransactionTemplate): UIO[Option[TransactionTemplate]] =
    database.transactAs(transactionTemplate.ownerId) {
      // One at a time for each owner, or several at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('transaction_templates:' || ${transactionTemplate.ownerId}, 0))) AS l"
          .query[Int]
          .run()
      val count =
        sql"SELECT count(*) FROM budget.transaction_templates WHERE owner_id = ${transactionTemplate.ownerId}"
          .query[Long]
          .run()
          .sum
      if (count >= TransactionTemplate.MaxPerOwner) None
      else
        sql"""INSERT INTO budget.transaction_templates ($Columns) VALUES ($transactionTemplate)
              ON CONFLICT (owner_id, name) DO NOTHING RETURNING $Columns"""
          .returning[TransactionTemplate]
          .run()
          .headOption
    }

  def list(owner: Subject): UIO[List[TransactionTemplate]] =
    database.readAs(owner)(
      sql"""SELECT $Columns FROM budget.transaction_templates WHERE owner_id = $owner ORDER BY name
            LIMIT ${TransactionTemplate.MaxPerOwner}""".query[TransactionTemplate].run().toList
    )

  def find(
      owner: Subject,
      transactionTemplateId: TransactionTemplateId
  ): UIO[Option[TransactionTemplate]] =
    database.readAs(owner)(
      sql"SELECT $Columns FROM budget.transaction_templates WHERE id = $transactionTemplateId AND owner_id = $owner"
        .query[TransactionTemplate]
        .run()
        .headOption
    )

  /**
    * False if there was none.
    */
  def delete(owner: Subject, transactionTemplateId: TransactionTemplateId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM budget.transaction_templates WHERE id = $transactionTemplateId AND owner_id = $owner".update
        .run() > 0
    )

}

object TransactionTemplateRepository {

  val layer: URLayer[UserDatabase, TransactionTemplateRepository] =
    ZLayer.derive[TransactionTemplateRepository]

}
