package moneystack.repository.accounting

import moneystack.model.accounting.*
import moneystack.repository.accounting.AccountingColumnCodecs.given
import com.augustnagro.magnum.*

/**
  * Customers and vendors.
  */
object ContactRepository {

  private val Cols = SqlLiteral("id, kind, name, email, currency, active, created_at")

  def create(contact: Contact)(using DbCon): Contact =
    sql"INSERT INTO accounting.contacts ($Cols) VALUES ($contact) RETURNING $Cols"
      .returning[Contact]
      .run()
      .head

  def list(kind: Option[ContactKind])(using DbCon): List[Contact] =
    kind
      .fold(sql"SELECT $Cols FROM accounting.contacts ORDER BY name")(k =>
        sql"SELECT $Cols FROM accounting.contacts WHERE kind = $k ORDER BY name"
      )
      .query[Contact]
      .run()
      .toList

  def find(id: ContactId)(using DbCon): Option[Contact] =
    sql"SELECT $Cols FROM accounting.contacts WHERE id = $id".query[Contact].run().headOption

  def setActive(id: ContactId, active: Boolean)(using DbCon): Option[Contact] =
    sql"UPDATE accounting.contacts SET active = $active WHERE id = $id RETURNING $Cols"
      .returning[Contact]
      .run()
      .headOption

}
