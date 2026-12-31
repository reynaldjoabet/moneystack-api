package moneystack.repository.accounting

import zio.*

import moneystack.repository.codecs.given
import com.augustnagro.magnum.*
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject

/**
  * Who may use the ledger of the company. The API only reads this: an administrator adds and
  * removes people, with SQL.
  */
final class AccountantRepository(database: PostgresDatabase) {

  def contains(user: Subject): UIO[Boolean] =
    database.connectOrDie(
      sql"SELECT EXISTS (SELECT 1 FROM accounting.accountant WHERE subject = $user)"
        .query[Boolean]
        .run()
        .contains(true)
    )

}

object AccountantRepository {
  val layer: URLayer[PostgresDatabase, AccountantRepository] = ZLayer.derive[AccountantRepository]
}
