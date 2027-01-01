package moneystack.repository.budget

import java.time.Instant

import zio.{Tag as _, *}

import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.repository.codecs.budget.{transactionJson, given}
import moneystack.repository.codecs.given
import moneystack.repository.UserDatabase
import resourceserver.infra.PostgresDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Turns two categories, payees, tags or accounts of one owner into one. Everything that referred
  * to `from` refers to `into` afterwards, and `from` is gone; all of it in one transaction.
  *
  * Both rows are locked first, always in the same order. A request that uses `from` at the same
  * moment has either finished, and what it wrote is moved too, or it finds `from` gone. The
  * exception is an id in a list (tags, the filters of a budget), which no foreign key protects: a
  * request that checked it just before can still write it just after. Such an id matches nothing.
  */
final class MergeRepository(database: UserDatabase) {

  import MergeRepository.*

  def mergeCategories(
      owner: Subject,
      from: CategoryId,
      into: CategoryId
  ): IO[BudgetError, MergeReport] =
    database.transactOrRollbackAs(owner) {
      val categories =
        sql"""SELECT id, owner_id, name, kind, parent_id, colour, archived, default_tags FROM budget.categories
              WHERE id = ANY(${List(from, into)}) AND owner_id = $owner ORDER BY id FOR UPDATE"""
          .query[Category]
          .run()
      for {
        fromCategory <- categories.find(_.id == from).toRight(BudgetError.CategoryNotFound(from))
        intoCategory <- categories.find(_.id == into).toRight(BudgetError.CategoryNotFound(into))
        children      =
          sql"SELECT id FROM budget.categories WHERE parent_id = $from".query[CategoryId].run()
        _ <- Merges.categoriesFit(fromCategory, intoCategory, children.nonEmpty)
      } yield {
        val _ =
          sql"UPDATE budget.categories SET parent_id = $into WHERE parent_id = $from".update.run()
        val transactionIds =
          sql"UPDATE budget.transactions SET category_id = $into WHERE category_id = $from RETURNING id"
            .returning[TransactionId]
            .run()
        val splitTransactionIds =
          sql"UPDATE budget.transaction_splits SET category_id = $into WHERE category_id = $from RETURNING transaction_id"
            .returning[TransactionId]
            .run()
        val _ =
          sql"UPDATE budget.recurring_transactions SET category_id = $into WHERE category_id = $from".update
            .run()
        val _ =
          sql"UPDATE budget.payees SET default_category_id = $into WHERE default_category_id = $from".update
            .run()
        // What could be spent on the two together
        val _ = sql"""INSERT INTO budget.category_limits (budget_id, category_id, amount_minor)
                      SELECT budget_id, $into, amount_minor FROM budget.category_limits WHERE category_id = $from
                      ON CONFLICT (budget_id, category_id)
                      DO UPDATE SET amount_minor = category_limits.amount_minor + EXCLUDED.amount_minor""".update
          .run()
        // A budget that counted one of the two and left out the other counts both: it can't do half
        val _ = sql"""UPDATE budget.budgets
                      SET category_ids = ${replacing(SqlLiteral("category_ids"), from, into)},
                          excluded_category_ids =
                            CASE WHEN category_ids && ${List(from, into)}
                                 THEN array_remove(array_remove(excluded_category_ids, $from), $into)
                                 ELSE ${replacing(
            SqlLiteral("excluded_category_ids"),
            from,
            into
          )} END
                      WHERE owner_id = $owner AND ($from = ANY(category_ids) OR $from = ANY(excluded_category_ids))""".update
          .run()
        val _ =
          sql"UPDATE budget.transaction_templates SET category_id = $into WHERE category_id = $from".update
            .run()
        rewriteRules(owner)(Merges.categoryInRule(from, into))
        rewriteTrash(owner)(transaction =>
          Some(Merges.categoryInTransaction(from, into)(transaction))
        )
        PostgresDatabase.expectOneRow(
          sql"DELETE FROM budget.categories WHERE id = $from".update.run()
        )
        MergeReport((transactionIds ++ splitTransactionIds).distinct.size, 0)
      }
    }

  def mergePayees(owner: Subject, from: PayeeId, into: PayeeId): IO[BudgetError, MergeReport] =
    database.transactOrRollbackAs(owner) {
      val payees =
        sql"""SELECT id, owner_id, name, aliases, default_category_id FROM budget.payees
              WHERE id = ANY(${List(from, into)}) AND owner_id = $owner ORDER BY id FOR UPDATE"""
          .query[Payee]
          .run()
      for {
        fromPayee <- payees.find(_.id == from).toRight(BudgetError.PayeeNotFound(from))
        intoPayee <- payees.find(_.id == into).toRight(BudgetError.PayeeNotFound(into))
      } yield {
        val merged = Merges.payee(fromPayee, intoPayee)
        PostgresDatabase.expectOneRow(
          sql"""UPDATE budget.payees SET aliases = ${merged.aliases}, default_category_id = ${merged.defaultCategoryId}
                WHERE id = $into""".update.run()
        )
        val transactions =
          sql"UPDATE budget.transactions SET payee_id = $into WHERE payee_id = $from".update.run()
        val _ =
          sql"UPDATE budget.recurring_transactions SET payee_id = $into WHERE payee_id = $from".update
            .run()
        // Of two that say the same, one is enough
        val _ = sql"""DELETE FROM budget.rejected_recurring_transactions r WHERE r.payee_id = $from
                      AND EXISTS (SELECT 1 FROM budget.rejected_recurring_transactions o
                                  WHERE o.payee_id = $into AND o.account_id = r.account_id AND o.tx_kind = r.tx_kind
                                    AND o.title = r.title AND o.amount_minor = r.amount_minor)""".update
          .run()
        val _ =
          sql"UPDATE budget.rejected_recurring_transactions SET payee_id = $into WHERE payee_id = $from".update
            .run()
        val _ =
          sql"UPDATE budget.transaction_templates SET payee_id = $into WHERE payee_id = $from".update
            .run()
        rewriteRules(owner)(Merges.payeeInRule(from, into))
        rewriteTrash(owner)(transaction => Some(Merges.payeeInTransaction(from, into)(transaction)))
        PostgresDatabase.expectOneRow(sql"DELETE FROM budget.payees WHERE id = $from".update.run())
        MergeReport(transactions, 0)
      }
    }

  def mergeTags(owner: Subject, from: TagId, into: TagId): IO[BudgetError, MergeReport] =
    database.transactOrRollbackAs(owner) {
      val tagIds =
        sql"SELECT id FROM budget.tags WHERE id = ANY(${List(from, into)}) AND owner_id = $owner ORDER BY id FOR UPDATE"
          .query[TagId]
          .run()
      for {
        _ <- Either.cond(tagIds.contains(from), (), BudgetError.TagNotFound(from))
        _ <- Either.cond(tagIds.contains(into), (), BudgetError.TagNotFound(into))
      } yield {
        val transactionIds =
          sql"""UPDATE budget.transactions SET tags = ${replacing(SqlLiteral("tags"), from, into)}
                WHERE account_id IN (SELECT id FROM budget.accounts WHERE owner_id = $owner) AND $from = ANY(tags)
                RETURNING id""".returning[TransactionId].run()
        val splitTransactionIds =
          sql"""UPDATE budget.transaction_splits SET tags = ${replacing(
              SqlLiteral("tags"),
              from,
              into
            )}
                WHERE $from = ANY(tags) AND transaction_id IN (
                  SELECT t.id FROM budget.transactions t JOIN budget.accounts a ON a.id = t.account_id
                  WHERE a.owner_id = $owner)
                RETURNING transaction_id""".returning[TransactionId].run()
        val _ =
          sql"""UPDATE budget.categories SET default_tags = ${replacing(
              SqlLiteral("default_tags"),
              from,
              into
            )}
                WHERE owner_id = $owner AND $from = ANY(default_tags)""".update.run()
        val _ =
          sql"""UPDATE budget.transaction_templates SET tags = ${replacing(
              SqlLiteral("tags"),
              from,
              into
            )}
                WHERE owner_id = $owner AND $from = ANY(tags)""".update.run()
        rewriteRules(owner)(Merges.tagInRule(from, into))
        rewriteTrash(owner)(transaction => Some(Merges.tagInTransaction(from, into)(transaction)))
        PostgresDatabase.expectOneRow(sql"DELETE FROM budget.tags WHERE id = $from".update.run())
        MergeReport((transactionIds ++ splitTransactionIds).distinct.size, 0)
      }
    }

  /**
    * A transfer between the two can't stay, because an account has none to itself: without
    * `deleteTransfersBetween` they are a reason to refuse. The balance of `into` is afterwards the
    * one of both together.
    */
  def mergeBudgetAccounts(
      owner: Subject,
      from: BudgetAccountId,
      into: BudgetAccountId,
      deleteTransfersBetween: Boolean,
      at: Instant
  ): IO[BudgetError, MergeReport] =
    database.transactOrRollbackAs(owner) {
      val budgetAccounts =
        sql"""SELECT id, owner_id, name, kind, currency, opening_balance_minor, archived, created_at FROM budget.accounts
              WHERE id = ANY(${List(from, into)}) AND owner_id = $owner ORDER BY id FOR UPDATE"""
          .query[BudgetAccount]
          .run()
      for {
        fromBudgetAccount <-
          budgetAccounts.find(_.id == from).toRight(BudgetError.BudgetAccountNotFound(from))
        intoBudgetAccount <-
          budgetAccounts.find(_.id == into).toRight(BudgetError.BudgetAccountNotFound(into))
        _ <- Either.cond(
               fromBudgetAccount.currency == intoBudgetAccount.currency,
               (),
               BudgetError.Invalid("accounts in different currencies can't be merged")
             )
        mergedCount =
          sql"SELECT count(*) FROM budget.merged_accounts WHERE account_id = $from OR account_id = $into"
            .query[Long]
            .run()
            .sum
        _ <- Either.cond(
               mergedCount < MaxMerged,
               (),
               BudgetError.Invalid(s"at most $MaxMerged accounts can be merged into one")
             )
        // What each one added to the two balances together: nothing, unless it had a fee
        transferSums =
          sql"""DELETE FROM budget.transactions
                WHERE (account_id = $from AND to_account_id = $into) OR (account_id = $into AND to_account_id = $from)
                RETURNING coalesce(to_amount_minor, amount_minor) - amount_minor"""
            .returning[Long]
            .run()
        // The transaction is rolled back, so they are still there after a refusal
        _ <- Either.cond(
               transferSums.isEmpty || deleteTransfersBetween,
               (),
               BudgetError.TransfersBetween(transferSums.size)
             )
      } yield {
        val opening =
          transferSums.foldLeft(fromBudgetAccount.openingBalanceMinor)(Math.addExact(_, _))
        PostgresDatabase.expectOneRow(
          sql"UPDATE budget.accounts SET opening_balance_minor = opening_balance_minor + $opening WHERE id = $into".update
            .run()
        )
        val transactions =
          sql"UPDATE budget.transactions SET account_id = $into WHERE account_id = $from".update
            .run()
        val received =
          sql"UPDATE budget.transactions SET to_account_id = $into WHERE to_account_id = $from".update
            .run()
        // Their import keys hold the old id, so the next import has to know it
        val _ =
          sql"UPDATE budget.merged_accounts SET account_id = $into WHERE account_id = $from".update
            .run()
        val _ =
          sql"INSERT INTO budget.merged_accounts (merged_id, account_id, merged_at) VALUES ($from, $into, $at)".update
            .run()
        val _ =
          sql"UPDATE budget.recurring_transactions SET account_id = $into WHERE account_id = $from".update
            .run()
        val _ =
          sql"""DELETE FROM budget.rejected_recurring_transactions r WHERE r.account_id = $from
                      AND EXISTS (SELECT 1 FROM budget.rejected_recurring_transactions o
                                  WHERE o.account_id = $into AND o.payee_id IS NOT DISTINCT FROM r.payee_id
                                    AND o.tx_kind = r.tx_kind AND o.title = r.title AND o.amount_minor = r.amount_minor)""".update
            .run()
        val _ =
          sql"UPDATE budget.rejected_recurring_transactions SET account_id = $into WHERE account_id = $from".update
            .run()
        val _ =
          sql"UPDATE budget.imports SET account_id = $into WHERE account_id = $from".update.run()
        // From now on its bank fills the other one
        val _ =
          sql"UPDATE budget.connected_bank_accounts SET account_id = $into WHERE account_id = $from".update
            .run()
        val _ =
          sql"""UPDATE budget.budgets SET account_ids = ${replacing(
              SqlLiteral("account_ids"),
              from,
              into
            )}
                WHERE owner_id = $owner AND $from = ANY(account_ids)""".update.run()
        val _ = sql"""DELETE FROM budget.transaction_templates
                      WHERE (account_id = $from AND to_account_id = $into) OR (account_id = $into AND to_account_id = $from)""".update
          .run()
        val _ = sql"""UPDATE budget.transaction_templates
                      SET account_id = CASE WHEN account_id = $from THEN $into ELSE account_id END,
                          to_account_id = CASE WHEN to_account_id = $from THEN $into ELSE to_account_id END
                      WHERE account_id = $from OR to_account_id = $from""".update.run()
        rewriteRules(owner)(Merges.budgetAccountInRule(from, into))
        rewriteTrash(owner)(Merges.budgetAccountInTransaction(from, into))
        PostgresDatabase.expectOneRow(
          sql"DELETE FROM budget.accounts WHERE id = $from".update.run()
        )
        MergeReport(transactions + received, transferSums.size)
      }
    }

}

object MergeRepository {

  /**
    * Most accounts that became part of one. An import calculates a key for each of them, for every
    * row.
    */
  val MaxMerged = 20

  /**
    * The list of ids in `column` with `into` in the place of `from`, and never twice.
    */
  private def replacing[A: DbCodec](column: SqlLiteral, from: A, into: A): Frag =
    sql"CASE WHEN $into = ANY($column) THEN array_remove($column, $from) ELSE array_replace($column, $from, $into) END"

  private def rewriteRules(owner: Subject)(change: Rule => Rule)(using DbTx): Unit =
    sql"""SELECT id, owner_id, name, position, enabled, match_all, conditions, actions, match_count, created_at
          FROM budget.rules WHERE owner_id = $owner ORDER BY id FOR NO KEY UPDATE"""
      .query[Rule]
      .run()
      .foreach { rule =>
        val changed = change(rule)
        if (changed.conditions != rule.conditions || changed.actions != rule.actions)
          PostgresDatabase.expectOneRow(
            sql"""UPDATE budget.rules SET conditions = ${changed.conditions}, actions = ${changed.actions}
                  WHERE id = ${rule.id}""".update.run()
          )
      }

  /**
    * `None` drops the transaction from the trash.
    */
  private def rewriteTrash(owner: Subject)(change: Transaction => Option[Transaction])(using
      DbTx
  ): Unit = {
    given DbCodec[Transaction] = transactionJson
    val trashedTransactions    =
      sql"SELECT data::text FROM budget.transaction_trash WHERE owner_id = $owner ORDER BY id FOR NO KEY UPDATE"
        .query[Transaction]
        .run()
    trashedTransactions.foreach { trashedTransaction =>
      change(trashedTransaction) match {
        case Some(changed) if changed == trashedTransaction => ()
        case Some(changed)                                  =>
          PostgresDatabase.expectOneRow(
            sql"""UPDATE budget.transaction_trash SET data = $changed::jsonb, account_id = ${changed.budgetAccountId}
                  WHERE id = ${changed.id}""".update.run()
          )
        case None =>
          PostgresDatabase.expectOneRow(
            sql"DELETE FROM budget.transaction_trash WHERE id = ${trashedTransaction.id}".update
              .run()
          )
      }
    }
  }

  val layer: URLayer[UserDatabase, MergeRepository] = ZLayer.derive[MergeRepository]

}
