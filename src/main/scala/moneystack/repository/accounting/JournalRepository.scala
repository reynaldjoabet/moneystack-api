package moneystack.repository.accounting

import java.time.LocalDate
import java.util.UUID

import moneystack.model.accounting.*
import moneystack.repository.codecs.accounting.given
import moneystack.repository.codecs.given
import resourceserver.infra.PostgresDatabase
import com.augustnagro.magnum.*

/**
  * Append-only journal. The schema rejects UPDATE/DELETE on posted rows and checks at commit that
  * every entry balances in base currency.
  */
object JournalRepository {

  private val HeaderColumns =
    SqlLiteral("id, entry_date, reference, memo, currency, exchange_rate, source, source_id, created_by, created_at")

  private val LineColumns = SqlLiteral(
    "line_no, account_id, side, amount_minor, base_amount_minor, contact_id"
  )

  // All NULL in the only row while the books are open, which is read as `None`
  private val LockColumns = SqlLiteral(
    "lock_through, unlock_from, unlock_to, reason, updated_by, updated_at"
  )

  /**
    * Posts in the caller's transaction, honouring the period lock and `(source, sourceId)`
    * idempotency.
    */
  def post(journalEntry: JournalEntry)(using DbTx): PostingOutcome =
    // FOR SHARE on the lock row serialises postings against lock changes.
    sql"SELECT $LockColumns FROM accounting.ledger_lock WHERE id FOR SHARE"
      .query[Option[LedgerLock]]
      .run()
      .headOption
      .flatten match {
      case Some(l) if l.locks(journalEntry.header.date) => PostingOutcome.Locked(l)
      case _                                            =>
        val header = journalEntry.header
        // One statement answers both cases: our new entry, or the one already posted for this source (PostgreSQL 19).
        sql"""INSERT INTO accounting.journal_entries ($HeaderColumns) VALUES ($header)
              ON CONFLICT (source, source_id) DO SELECT
              RETURNING $HeaderColumns, old.id IS NULL"""
          .returning[(JournalHeader, Boolean)]
          .run()
          .head match {
          case (savedJournalHeader, true) =>
            val _ = batchUpdate(journalEntry.lines)(l =>
              sql"INSERT INTO accounting.journal_lines (entry_id, $LineColumns) VALUES (${header.id}, $l)".update
            )
            PostingOutcome.Posted(journalEntry.copy(header = savedJournalHeader))
          case (existingJournalHeader, false) => PostingOutcome.Duplicate(existingJournalHeader.id)
        }
    }

  def find(journalEntryId: JournalEntryId)(using DbCon): Option[JournalEntry] =
    sql"SELECT $HeaderColumns FROM accounting.journal_entries WHERE id = $journalEntryId"
      .query[JournalHeader]
      .run()
      .headOption
      .map { h =>
        JournalEntry(
          h,
          sql"SELECT $LineColumns FROM accounting.journal_lines WHERE entry_id = $journalEntryId ORDER BY line_no"
            .query[PostedJournalLine]
            .run()
            .toList
        )
      }

  def bySource(journalSource: JournalSource, sourceId: UUID)(using DbCon): Option[JournalEntryId] =
    sql"SELECT id FROM accounting.journal_entries WHERE source = $journalSource AND source_id = $sourceId"
      .query[JournalEntryId]
      .run()
      .headOption

  /**
    * The latest `limit` entries in the period, newest first, with their lines.
    */
  def list(from: LocalDate, to: LocalDate, limit: Int)(using DbCon): List[JournalEntry] = {
    val headers =
      sql"""SELECT $HeaderColumns FROM accounting.journal_entries WHERE entry_date BETWEEN $from AND $to
                        ORDER BY entry_date DESC, created_at DESC LIMIT $limit"""
        .query[JournalHeader]
        .run()
        .toList
    val ids   = headers.map(_.id)
    val lines =
      if (ids.isEmpty) Vector.empty
      else
        sql"SELECT entry_id, $LineColumns FROM accounting.journal_lines WHERE entry_id = ANY($ids) ORDER BY entry_id, line_no"
          .query[(JournalEntryId, PostedJournalLine)]
          .run()
    val linesByEntry =
      lines.groupMap((journalEntryId, _) => journalEntryId)((_, journalLine) => journalLine)
    headers.map(h => JournalEntry(h, linesByEntry.getOrElse(h.id, Vector.empty).toList))
  }

  private val AccountSums = SqlLiteral(
    """SELECT l.account_id,
              COALESCE(SUM(l.base_amount_minor) FILTER (WHERE l.side = 'debit'), 0)::int8,
              COALESCE(SUM(l.base_amount_minor) FILTER (WHERE l.side = 'credit'), 0)::int8
       FROM accounting.journal_lines l JOIN accounting.journal_entries e ON e.id = l.entry_id"""
  )

  def totalsThrough(to: LocalDate)(using DbCon): List[AccountTotals] =
    sql"$AccountSums WHERE e.entry_date <= $to GROUP BY l.account_id ORDER BY l.account_id"
      .query[AccountTotals]
      .run()
      .toList

  def totalsBetween(from: LocalDate, to: LocalDate)(using DbCon): List[AccountTotals] =
    sql"$AccountSums WHERE e.entry_date BETWEEN $from AND $to GROUP BY l.account_id ORDER BY l.account_id"
      .query[AccountTotals]
      .run()
      .toList

  def postings(from: LocalDate, to: LocalDate)(using DbCon): List[GeneralLedgerPosting] =
    sql"""SELECT e.id, e.entry_date, e.reference, e.memo, l.account_id, l.side, l.base_amount_minor
          FROM accounting.journal_lines l JOIN accounting.journal_entries e ON e.id = l.entry_id
          WHERE e.entry_date BETWEEN $from AND $to
          ORDER BY e.entry_date, e.created_at, e.id, l.line_no"""
      .query[GeneralLedgerPosting]
      .run()
      .toList

  def lock(using DbCon): Option[LedgerLock] =
    sql"SELECT $LockColumns FROM accounting.ledger_lock WHERE id"
      .query[Option[LedgerLock]]
      .run()
      .headOption
      .flatten

  /**
    * Answers the lock as it was saved.
    */
  def setLock(lock: LedgerLock)(using DbCon): LedgerLock = {
    val savedLedgerLocks =
      sql"UPDATE accounting.ledger_lock SET ($LockColumns) = ($lock) WHERE id RETURNING $LockColumns"
        .returning[LedgerLock]
        .run()
    PostgresDatabase.expectOneRow(savedLedgerLocks.size)
    savedLedgerLocks.head
  }

  def clearLock(using DbCon): Unit =
    PostgresDatabase.expectOneRow(
      sql"""UPDATE accounting.ledger_lock SET lock_through = NULL, unlock_from = NULL, unlock_to = NULL,
                   reason = NULL, updated_by = NULL, updated_at = NULL
            WHERE id""".update.run()
    )

}
