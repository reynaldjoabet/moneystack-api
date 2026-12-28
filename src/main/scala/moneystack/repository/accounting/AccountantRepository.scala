package moneystack.repository.accounting

import zio.*

import com.augustnagro.magnum.*
import moneystack.repository.ColumnCodecs.given
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject

/**
  * Who may use the ledger of the company. The API only reads this: an administrator adds and
  * removes people, with SQL.
  */
final class AccountantRepository(database: CommonDatabase) {

  def contains(user: Subject): UIO[Boolean] =
    database.connect(
      sql"SELECT EXISTS (SELECT 1 FROM accounting.accountant WHERE subject = $user)"
        .query[Boolean]
        .run()
        .contains(true)
    )

}

object AccountantRepository {
  val layer: URLayer[CommonDatabase, AccountantRepository] = ZLayer.derive[AccountantRepository]
}
