package moneystack.repository.accounting

import moneystack.model.accounting.*
import moneystack.repository.codecs.accounting.given
import moneystack.repository.codecs.given
import resourceserver.infra.PostgresDatabase
import com.augustnagro.magnum.*

/**
  * Bank feed transactions and the rules that categorise them.
  */
object BankingRepository {

  // Before and after the conditions, in the order of `BankRule`'s fields
  private val RuleColumns = SqlLiteral("id, name, priority, apply_to, conjunction")

  private val RuleActionColumns =
    SqlLiteral("account_id, contact_id, auto_categorize, active, created_at")

  def createRule(bankRule: BankRule)(using DbTx): BankRule = {
    val savedBankRule =
      sql"""INSERT INTO accounting.bank_rules ($RuleColumns, $RuleActionColumns)
            VALUES (${bankRule.id}, ${bankRule.name}, ${bankRule.priority}, ${bankRule.applyTo}, ${bankRule.conjunction},
                    ${bankRule.accountId}, ${bankRule.contactId}, ${bankRule.autoCategorize}, ${bankRule.active},
                    ${bankRule.createdAt})
            RETURNING $RuleColumns, ${bankRule.conditions}::jsonb, $RuleActionColumns"""
        .returning[BankRule]
        .run()
        .head
    val _ = batchUpdate(bankRule.conditions.zipWithIndex)((c, i) =>
      sql"""INSERT INTO accounting.bank_rule_conditions (rule_id, position, field, operator, value)
            VALUES (${bankRule.id}, ${i + 1}, $c)""".update
    )
    savedBankRule
  }

  def rules(using DbCon): List[BankRule] =
    sql"""SELECT $RuleColumns,
                 (SELECT coalesce(jsonb_agg(jsonb_build_object('field', c.field, 'operator', c.operator, 'value', c.value)
                                            ORDER BY c.position), '[]')
                  FROM accounting.bank_rule_conditions c WHERE c.rule_id = r.id),
                 $RuleActionColumns
          FROM accounting.bank_rules r ORDER BY priority, created_at"""
      .query[BankRule]
      .run()
      .toList

  def setRuleActive(bankRuleId: BankRuleId, active: Boolean)(using DbCon): Boolean =
    sql"UPDATE accounting.bank_rules SET active = $active WHERE id = $bankRuleId".update.run() > 0

  private val TransactionColumns = SqlLiteral(
    """id, account_id, tx_date, description, amount_minor, external_id, status, rule_id,
       category_account_id, contact_id, entry_id, posting_id, created_at"""
  )

  /**
    * Inserts each transaction unless `(accountId, externalId)` was already imported, in one batch,
    * and answers the new ones. Their ids are new, so reading them back by id finds exactly the
    * inserted ones.
    */
  def insertTransactions(
      bankTransactions: List[BankTransaction]
  )(using DbTx): List[BankTransaction] =
    if (bankTransactions.isEmpty) Nil
    else {
      val _ = batchUpdate(bankTransactions)(tx =>
        sql"INSERT INTO accounting.bank_transactions ($TransactionColumns) VALUES ($tx) ON CONFLICT (account_id, external_id) DO NOTHING".update
      )
      val ids = bankTransactions.map(_.id)
      sql"SELECT $TransactionColumns FROM accounting.bank_transactions WHERE id = ANY($ids) ORDER BY tx_date, created_at, id"
        .query[BankTransaction]
        .run()
        .toList
    }

  def transactions(
      ledgerAccountId: Option[LedgerAccountId],
      bankTransactionStatus: Option[BankTransactionStatus],
      limit: Int
  )(using
      DbCon
  ): List[BankTransaction] = {
    val byAccount: Frag = ledgerAccountId.fold(sql"")(a => sql"AND account_id = $a")
    val byStatus: Frag  = bankTransactionStatus.fold(sql"")(s => sql"AND status = $s")
    sql"""SELECT $TransactionColumns FROM accounting.bank_transactions WHERE true $byAccount $byStatus
          ORDER BY tx_date DESC, created_at DESC LIMIT $limit""".query[BankTransaction].run().toList
  }

  def findForUpdate(bankTransactionId: BankTransactionId)(using DbTx): Option[BankTransaction] =
    sql"SELECT $TransactionColumns FROM accounting.bank_transactions WHERE id = $bankTransactionId FOR NO KEY UPDATE"
      .query[BankTransaction]
      .run()
      .headOption

  def update(bankTransaction: BankTransaction)(using DbTx): Unit =
    PostgresDatabase.expectOneRow(
      sql"""UPDATE accounting.bank_transactions
            SET status = ${bankTransaction.status}, rule_id = ${bankTransaction.ruleId}, category_account_id = ${bankTransaction.categoryAccountId},
                contact_id = ${bankTransaction.contactId}, entry_id = ${bankTransaction.entryId}, posting_id = ${bankTransaction.postingId}
            WHERE id = ${bankTransaction.id}""".update.run()
    )

  def setRule(bankTransactionId: BankTransactionId, bankRuleId: Option[BankRuleId])(using
      DbCon
  ): Unit =
    PostgresDatabase.expectOneRow(
      sql"UPDATE accounting.bank_transactions SET rule_id = $bankRuleId WHERE id = $bankTransactionId".update
        .run()
    )

}
