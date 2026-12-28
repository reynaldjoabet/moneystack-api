package moneystack.repository.accounting

import moneystack.model.accounting.*
import moneystack.repository.accounting.AccountingColumnCodecs.given
import com.augustnagro.magnum.*

/**
  * Chart of accounts. Like every accounting repository, it runs on the caller's connection or
  * transaction.
  */
object LedgerAccountRepository {

  private val Columns = SqlLiteral(
    "id, code, name, account_type, currency, parent_id, active, created_at"
  )

  /**
    * `None` when the code is taken, also by a request at the same moment (the unique key decides).
    */
  def create(account: Account)(using DbCon): Option[Account] =
    sql"INSERT INTO accounting.ledger_accounts ($Columns) VALUES ($account) ON CONFLICT (code) DO NOTHING RETURNING $Columns"
      .returning[Account]
      .run()
      .headOption

  /**
    * Inserts unless an account with the same id or code exists.
    */
  def ensure(account: Account)(using DbCon): Unit = {
    val _ =
      sql"INSERT INTO accounting.ledger_accounts ($Columns) VALUES ($account) ON CONFLICT DO NOTHING".update
        .run()
  }

  def list(using DbCon): List[Account] =
    sql"SELECT $Columns FROM accounting.ledger_accounts ORDER BY code".query[Account].run().toList

  def setActive(accountId: AccountId, active: Boolean)(using DbCon): Option[Account] =
    sql"UPDATE accounting.ledger_accounts SET active = $active WHERE id = $accountId RETURNING $Columns"
      .returning[Account]
      .run()
      .headOption

}
