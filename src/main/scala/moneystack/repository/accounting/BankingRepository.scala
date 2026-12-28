package moneystack.repository.accounting

import moneystack.model.accounting.*
import moneystack.repository.accounting.AccountingColumnCodecs.{given, *}
import resourceserver.infra.CommonDatabase
import com.augustnagro.magnum.*

/**
  * Bank feed transactions and the rules that categorise them.
  */
object BankingRepository {

  private val RuleCols =
    SqlLiteral("id, name, priority, apply_to, conjunction, account_id, contact_id, auto_categorize, active, created_at")

  def createRule(rule: BankRule)(using DbTx): BankRule = {
    val row = RuleRow.of(rule)
    val _   = sql"INSERT INTO accounting.bank_rules ($RuleCols) VALUES ($row)".update.run()
    val _   = batchUpdate(rule.conditions.zipWithIndex)((c, i) =>
      sql"""INSERT INTO accounting.bank_rule_conditions (rule_id, position, field, operator, value)
            VALUES (${rule.id}, ${i + 1}, $c)""".update
    )
    rule
  }

  def rules(using DbCon): List[BankRule] = {
    val found = sql"SELECT $RuleCols FROM accounting.bank_rules ORDER BY priority, created_at"
      .query[RuleRow]
      .run()
    val cs =
      sql"SELECT rule_id, field, operator, value FROM accounting.bank_rule_conditions ORDER BY rule_id, position"
        .query[(BankRuleId, RuleCondition)]
        .run()
    val byRule = cs.groupMap(_._1)(_._2)
    found.map(r => r.toRule(byRule.getOrElse(r.id, Vector.empty).toList)).toList
  }

  def setRuleActive(id: BankRuleId, active: Boolean)(using DbCon): Boolean =
    sql"UPDATE accounting.bank_rules SET active = $active WHERE id = $id".update.run() > 0

  private val TxCols = SqlLiteral(
    """id, account_id, tx_date, description, amount_minor, external_id, status, rule_id,
       category_account_id, contact_id, entry_id, posting_id, created_at"""
  )

  /**
    * Inserts each transaction unless `(accountId, externalId)` was already imported, in one batch,
    * and answers the new ones. Their ids are new, so reading them back by id finds exactly the
    * inserted ones.
    */
  def insertTransactions(transactions: List[BankTransaction])(using DbTx): List[BankTransaction] =
    if (transactions.isEmpty) Nil
    else {
      val _ = batchUpdate(transactions)(tx =>
        sql"INSERT INTO accounting.bank_transactions ($TxCols) VALUES ($tx) ON CONFLICT (account_id, external_id) DO NOTHING".update
      )
      val ids = transactions.map(_.id)
      sql"SELECT $TxCols FROM accounting.bank_transactions WHERE id = ANY($ids) ORDER BY tx_date, created_at, id"
        .query[BankTransaction]
        .run()
        .toList
    }

  def transactions(accountId: Option[AccountId], status: Option[BankTxStatus], limit: Int)(using
      DbCon
  ): List[BankTransaction] = {
    val byAccount: Frag = accountId.fold(sql"")(a => sql"AND account_id = $a")
    val byStatus: Frag  = status.fold(sql"")(s => sql"AND status = $s")
    sql"""SELECT $TxCols FROM accounting.bank_transactions WHERE true $byAccount $byStatus
          ORDER BY tx_date DESC, created_at DESC LIMIT $limit""".query[BankTransaction].run().toList
  }

  def findForUpdate(id: BankTransactionId)(using DbTx): Option[BankTransaction] =
    sql"SELECT $TxCols FROM accounting.bank_transactions WHERE id = $id FOR NO KEY UPDATE"
      .query[BankTransaction]
      .run()
      .headOption

  def update(transaction: BankTransaction)(using DbTx): Unit =
    CommonDatabase.expectOne(
      sql"""UPDATE accounting.bank_transactions
            SET status = ${transaction.status}, rule_id = ${transaction.ruleId}, category_account_id = ${transaction.categoryAccountId},
                contact_id = ${transaction.contactId}, entry_id = ${transaction.entryId}, posting_id = ${transaction.postingId}
            WHERE id = ${transaction.id}""".update.run()
    )

  def setRule(id: BankTransactionId, ruleId: Option[BankRuleId])(using DbCon): Unit =
    CommonDatabase.expectOne(
      sql"UPDATE accounting.bank_transactions SET rule_id = $ruleId WHERE id = $id".update.run()
    )

}
