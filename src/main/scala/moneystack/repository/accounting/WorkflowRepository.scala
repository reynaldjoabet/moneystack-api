package moneystack.repository.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.accounting.*
import moneystack.model.text.FreeText
import moneystack.repository.accounting.AccountingColumnCodecs.given
import resourceserver.infra.CommonDatabase
import com.augustnagro.magnum.*

/**
  * A ledger line on an account, raw, for reconciliation.
  */
final case class AccountLine(
    entryId: JournalEntryId,
    lineNo: Int,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    side: Side,
    amountMinor: Long,
    baseAmountMinor: Long,
    cleared: Boolean
) derives DbCodec

/**
  * Document drafts, history and recurring templates, and bank reconciliations.
  */
object WorkflowRepository {

  private val DraftColumns = SqlLiteral(
    "id, kind, contact_id, payload, created_by, created_at, updated_at"
  )

  def saveDraft(draft: Draft)(using DbCon): Draft =
    sql"""INSERT INTO accounting.document_drafts ($DraftColumns) VALUES ($draft)
          ON CONFLICT (id) DO UPDATE SET contact_id = EXCLUDED.contact_id, payload = EXCLUDED.payload, updated_at = EXCLUDED.updated_at
          RETURNING $DraftColumns""".returning[Draft].run().head

  def drafts(documentKind: DocumentKind)(using DbCon): List[Draft] =
    sql"SELECT $DraftColumns FROM accounting.document_drafts WHERE kind = $documentKind ORDER BY updated_at DESC"
      .query[Draft]
      .run()
      .toList

  /**
    * Locked, so that a draft being issued can't be saved again at the same moment.
    */
  def findDraftForUpdate(draftId: DraftId)(using DbTx): Option[Draft] =
    sql"SELECT $DraftColumns FROM accounting.document_drafts WHERE id = $draftId FOR NO KEY UPDATE"
      .query[Draft]
      .run()
      .headOption

  def deleteDraft(draftId: DraftId)(using DbCon): Boolean =
    sql"DELETE FROM accounting.document_drafts WHERE id = $draftId".update.run() > 0

  /**
    * Deletes the draft and answers it, in one statement: of two requests issuing it, only one gets
    * it.
    */
  def takeDraft(draftId: DraftId)(using DbTx): Option[Draft] =
    sql"DELETE FROM accounting.document_drafts WHERE id = $draftId RETURNING $DraftColumns"
      .returning[Draft]
      .run()
      .headOption

  /**
    * Answers the event as it was saved.
    */
  def addEvent(event: DocumentEvent)(using DbCon): DocumentEvent =
    sql"""INSERT INTO accounting.document_events (document_id, kind, note, by_user, at) VALUES ($event)
          RETURNING document_id, kind, note, by_user, at""".returning[DocumentEvent].run().head

  def events(documentId: DocumentId)(using DbCon): List[DocumentEvent] =
    sql"SELECT document_id, kind, note, by_user, at FROM accounting.document_events WHERE document_id = $documentId ORDER BY at, id"
      .query[DocumentEvent]
      .run()
      .toList

  private val RecurringDocumentColumns = SqlLiteral(
    "id, kind, contact_id, payload, every, every_n, start_date, end_date, max_occurrences, next_index, active, created_by, created_at"
  )

  def createRecurringDocument(
      recurringDocument: RecurringDocument
  )(using DbCon): RecurringDocument =
    sql"INSERT INTO accounting.recurring_documents ($RecurringDocumentColumns) VALUES ($recurringDocument) RETURNING $RecurringDocumentColumns"
      .returning[RecurringDocument]
      .run()
      .head

  def recurringDocuments(using DbCon): List[RecurringDocument] =
    sql"SELECT $RecurringDocumentColumns FROM accounting.recurring_documents ORDER BY created_at"
      .query[RecurringDocument]
      .run()
      .toList

  def setRecurringDocumentActive(recurringDocumentId: RecurringDocumentId, active: Boolean)(using
      DbCon
  ): Option[RecurringDocument] =
    sql"UPDATE accounting.recurring_documents SET active = $active WHERE id = $recurringDocumentId RETURNING $RecurringDocumentColumns"
      .returning[RecurringDocument]
      .run()
      .headOption

  /**
    * Locks an active template and answers the occurrence it issues next. Runs that overlap wait
    * here, and the later one then sees the index the earlier one moved on to.
    */
  def nextIndexForUpdate(recurringDocumentId: RecurringDocumentId)(using DbTx): Option[Int] =
    sql"SELECT next_index FROM accounting.recurring_documents WHERE id = $recurringDocumentId AND active FOR NO KEY UPDATE"
      .query[Int]
      .run()
      .headOption

  /**
    * Records that occurrence `n` was issued as `document` and moves the template on; the template
    * must be locked.
    */
  def recordRun(recurringDocumentId: RecurringDocumentId, n: Int, documentId: DocumentId)(using
      DbTx
  ): Unit = {
    val next = n + 1
    val _    =
      sql"INSERT INTO accounting.recurring_runs (recurring_id, occurrence, document_id) VALUES ($recurringDocumentId, $n, $documentId)".update
        .run()
    CommonDatabase.expectOneRow(
      sql"UPDATE accounting.recurring_documents SET next_index = $next WHERE id = $recurringDocumentId AND next_index = $n".update
        .run()
    )
  }

  private val ReconciliationColumns =
    SqlLiteral("id, account_id, period_start, period_end, opening_minor, closing_minor, status, created_by, created_at, closed_at")

  /**
    * `None` when the account already has an open reconciliation, also one started at the same
    * moment.
    */
  def createReconciliation(reconciliation: Reconciliation)(using DbCon): Option[Reconciliation] =
    sql"""INSERT INTO accounting.reconciliations ($ReconciliationColumns) VALUES ($reconciliation)
          ON CONFLICT (account_id) WHERE status = 'open' DO NOTHING RETURNING $ReconciliationColumns"""
      .returning[Reconciliation]
      .run()
      .headOption

  def reconciliation(reconciliationId: ReconciliationId)(using DbCon): Option[Reconciliation] =
    sql"SELECT $ReconciliationColumns FROM accounting.reconciliations WHERE id = $reconciliationId"
      .query[Reconciliation]
      .run()
      .headOption

  /**
    * Locked, so that no line is ticked off or back on while somebody closes it.
    */
  def reconciliationForUpdate(
      reconciliationId: ReconciliationId
  )(using DbTx): Option[Reconciliation] =
    sql"SELECT $ReconciliationColumns FROM accounting.reconciliations WHERE id = $reconciliationId FOR NO KEY UPDATE"
      .query[Reconciliation]
      .run()
      .headOption

  def reconciliations(ledgerAccountId: LedgerAccountId)(using DbCon): List[Reconciliation] =
    sql"SELECT $ReconciliationColumns FROM accounting.reconciliations WHERE account_id = $ledgerAccountId ORDER BY period_end DESC"
      .query[Reconciliation]
      .run()
      .toList

  def lastClosed(ledgerAccountId: LedgerAccountId)(using DbCon): Option[Reconciliation] =
    sql"""SELECT $ReconciliationColumns FROM accounting.reconciliations WHERE account_id = $ledgerAccountId AND status = 'closed'
          ORDER BY period_end DESC, closed_at DESC LIMIT 1""".query[Reconciliation].run().headOption

  /**
    * Lines up to the period end not ticked off elsewhere, with whether this reconciliation ticked
    * them.
    */
  def accountLines(reconciliation: Reconciliation)(using DbCon): List[AccountLine] =
    sql"""SELECT l.entry_id, l.line_no, e.entry_date, e.reference, e.memo, l.side, l.amount_minor, l.base_amount_minor,
                 COALESCE(r.reconciliation_id = ${reconciliation.id}, false)
          FROM accounting.journal_lines l
            JOIN accounting.journal_entries e ON e.id = l.entry_id
            LEFT JOIN accounting.reconciled_lines r ON r.entry_id = l.entry_id AND r.line_no = l.line_no
          WHERE l.account_id = ${reconciliation.accountId} AND e.entry_date <= ${reconciliation.periodEnd}
            AND (r.reconciliation_id IS NULL OR r.reconciliation_id = ${reconciliation.id})
          ORDER BY e.entry_date, e.created_at, l.line_no""".query[AccountLine].run().toList

  /**
    * Ticks the lines off, or back on, in one batch.
    */
  def setCleared(
      reconciliationId: ReconciliationId,
      lines: List[(JournalEntryId, Int)],
      cleared: Boolean
  )(using
      DbTx
  ): Unit = {
    val _ =
      if (cleared)
        batchUpdate(lines)((e, n) =>
          sql"""INSERT INTO accounting.reconciled_lines (reconciliation_id, entry_id, line_no) VALUES ($reconciliationId, $e, $n)
                ON CONFLICT (entry_id, line_no) DO NOTHING""".update
        )
      else
        batchUpdate(lines)((e, n) =>
          sql"DELETE FROM accounting.reconciled_lines WHERE reconciliation_id = $reconciliationId AND entry_id = $e AND line_no = $n".update
        )
  }

  /**
    * Closes an open reconciliation, and answers it closed; `None` when it isn't open any more.
    */
  def close(reconciliationId: ReconciliationId, at: Instant)(using
      DbCon
  ): Option[Reconciliation] =
    sql"""UPDATE accounting.reconciliations SET status = 'closed', closed_at = $at
          WHERE id = $reconciliationId AND status = 'open' RETURNING $ReconciliationColumns"""
      .returning[Reconciliation]
      .run()
      .headOption

}
