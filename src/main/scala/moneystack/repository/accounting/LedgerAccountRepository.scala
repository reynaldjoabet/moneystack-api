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
  def create(ledgerAccount: LedgerAccount)(using DbCon): Option[LedgerAccount] =
    sql"INSERT INTO accounting.ledger_accounts ($Columns) VALUES ($ledgerAccount) ON CONFLICT (code) DO NOTHING RETURNING $Columns"
      .returning[LedgerAccount]
      .run()
      .headOption

  /**
    * Inserts unless an account with the same id or code exists.
    */
  def ensure(ledgerAccount: LedgerAccount)(using DbCon): Unit = {
    val _ =
      sql"INSERT INTO accounting.ledger_accounts ($Columns) VALUES ($ledgerAccount) ON CONFLICT DO NOTHING".update
        .run()
  }

  def list(using DbCon): List[LedgerAccount] =
    sql"SELECT $Columns FROM accounting.ledger_accounts ORDER BY code"
      .query[LedgerAccount]
      .run()
      .toList

  def setActive(ledgerAccountId: LedgerAccountId, active: Boolean)(using
      DbCon
  ): Option[LedgerAccount] =
    sql"UPDATE accounting.ledger_accounts SET active = $active WHERE id = $ledgerAccountId RETURNING $Columns"
      .returning[LedgerAccount]
      .run()
      .headOption

}
