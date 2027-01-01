package moneystack.repository.accounting

import zio.*

import moneystack.repository.codecs.given
import moneystack.repository.UserDatabase
import com.augustnagro.magnum.*
import resourceserver.model.jose.Subject

/**
  * Who may use the ledger of the company. The API only reads this: an administrator adds and
  * removes people, with SQL.
  */
final class AccountantRepository(database: UserDatabase) {

  def contains(user: Subject): UIO[Boolean] =
    database.connectWithoutUser(
      sql"SELECT EXISTS (SELECT 1 FROM accounting.accountant WHERE subject = $user)"
        .query[Boolean]
        .run()
        .contains(true)
    )

}

object AccountantRepository {
  val layer: URLayer[UserDatabase, AccountantRepository] = ZLayer.derive[AccountantRepository]
}
