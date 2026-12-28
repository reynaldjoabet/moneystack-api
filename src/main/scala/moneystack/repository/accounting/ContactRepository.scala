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

  def list(contactKind: Option[ContactKind])(using DbCon): List[Contact] =
    contactKind
      .fold(sql"SELECT $Cols FROM accounting.contacts ORDER BY name")(k =>
        sql"SELECT $Cols FROM accounting.contacts WHERE kind = $k ORDER BY name"
      )
      .query[Contact]
      .run()
      .toList

  def find(contactId: ContactId)(using DbCon): Option[Contact] =
    sql"SELECT $Cols FROM accounting.contacts WHERE id = $contactId".query[Contact].run().headOption

  def setActive(contactId: ContactId, active: Boolean)(using DbCon): Option[Contact] =
    sql"UPDATE accounting.contacts SET active = $active WHERE id = $contactId RETURNING $Cols"
      .returning[Contact]
      .run()
      .headOption

}
