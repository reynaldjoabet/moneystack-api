package moneystack.repository.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.repository.codecs.accounting.given
import resourceserver.infra.PostgresDatabase
import com.augustnagro.magnum.*

/**
  * Invoices and bills. Headers gain only `voided_on` after issue; lines never change.
  */
object DocumentRepository {

  private val Columns = SqlLiteral(
    """id, kind, number, contact_id, issue_date, due_date, currency, exchange_rate, reference, memo,
       subtotal_minor, tax_minor, total_minor, control_base_minor, entry_id, voided_on, created_by, created_at"""
  )

  private val LineColumns = SqlLiteral(
    "line_no, item_id, description, quantity, unit_price_minor, account_id, tax_rate_id, tax_bps, amount_minor, tax_minor"
  )

  private val ActiveAllocations =
    SqlLiteral("accounting.settlement_allocations a JOIN accounting.settlements s ON s.id = a.settlement_id AND s.voided_on IS NULL")

  /**
    * Allocates the next number in `series` inside the caller's transaction (gapless).
    */
  def nextNumber(series: String)(using DbTx): Long =
    sql"UPDATE accounting.document_sequences SET next_value = next_value + 1 WHERE series = $series RETURNING next_value - 1"
      .returning[Long]
      .run()
      .head

  /**
    * Answers the header as it was saved.
    */
  def insert(document: Document, documentLines: List[DocumentLine])(using DbTx): Document = {
    val savedDocument =
      sql"INSERT INTO accounting.documents ($Columns) VALUES ($document) RETURNING $Columns"
        .returning[Document]
        .run()
        .head
    val _ = batchUpdate(documentLines)(l =>
      sql"INSERT INTO accounting.document_lines (document_id, $LineColumns) VALUES (${document.id}, $l)".update
    )
    savedDocument
  }

  def find(documentId: DocumentId)(using DbCon): Option[Document] =
    sql"SELECT $Columns FROM accounting.documents WHERE id = $documentId"
      .query[Document]
      .run()
      .headOption

  def findForUpdate(documentId: DocumentId)(using DbTx): Option[Document] =
    sql"SELECT $Columns FROM accounting.documents WHERE id = $documentId FOR NO KEY UPDATE"
      .query[Document]
      .run()
      .headOption

  def lines(documentId: DocumentId)(using DbCon): List[DocumentLine] =
    sql"SELECT $LineColumns FROM accounting.document_lines WHERE document_id = $documentId ORDER BY line_no"
      .query[DocumentLine]
      .run()
      .toList

  /**
    * Amount and document-rate base already settled by non-voided settlements.
    */
  def paid(documentId: DocumentId)(using DbCon): (amountMinor: Long, documentBaseMinor: Long) =
    sql"""SELECT COALESCE(SUM(a.amount_minor), 0)::int8, COALESCE(SUM(a.document_base_minor), 0)::int8
          FROM $ActiveAllocations WHERE a.document_id = $documentId"""
      .query[(Long, Long)]
      .run()
      .head

  def list(
      documentKind: DocumentKind,
      from: LocalDate,
      to: LocalDate,
      contactId: Option[ContactId],
      limit: Int
  )(using
      DbCon
  ): List[(Document, Long)] = {
    val byContact: Frag = contactId.fold(sql"")(c => sql"AND contact_id = $c")
    sql"""SELECT $Columns,
                 (SELECT COALESCE(SUM(a.amount_minor), 0)::int8 FROM $ActiveAllocations WHERE a.document_id = documents.id)
          FROM accounting.documents
          WHERE kind = $documentKind AND issue_date BETWEEN $from AND $to $byContact
          ORDER BY issue_date DESC, number DESC LIMIT $limit""".query[(Document, Long)].run().toList
  }

  def markVoided(documentId: DocumentId, on: LocalDate)(using DbTx): Unit =
    PostgresDatabase.expectOneRow(
      sql"UPDATE accounting.documents SET voided_on = $on WHERE id = $documentId".update.run()
    )

  /**
    * Documents open on `asOf`: settlements count once dated on or before it and not voided by then;
    * same for documents.
    */
  def openItems(documentKind: DocumentKind, asOf: LocalDate)(using DbCon): List[OpenItem] = {
    val settledAsOf: Frag =
      sql"""FROM accounting.settlement_allocations a JOIN accounting.settlements s ON s.id = a.settlement_id
            WHERE a.document_id = d.id AND s.settle_date <= $asOf AND (s.voided_on IS NULL OR s.voided_on > $asOf)"""
    sql"""SELECT d.id, d.number, d.contact_id, d.issue_date, d.due_date, d.currency, d.total_minor,
                 COALESCE((SELECT SUM(a.amount_minor) $settledAsOf), 0)::int8,
                 d.control_base_minor,
                 COALESCE((SELECT SUM(a.document_base_minor) $settledAsOf), 0)::int8
          FROM accounting.documents d
          WHERE d.kind = $documentKind AND d.issue_date <= $asOf AND (d.voided_on IS NULL OR d.voided_on > $asOf)
          ORDER BY d.due_date, d.number""".query[OpenItem].run().toList
  }

  def taxActivity(from: LocalDate, to: LocalDate)(using DbCon): List[TaxActivity] =
    sql"""SELECT d.kind, l.tax_rate_id,
                 SUM(ROUND(l.amount_minor * d.exchange_rate))::int8,
                 SUM(ROUND(l.tax_minor * d.exchange_rate))::int8
          FROM accounting.document_lines l JOIN accounting.documents d ON d.id = l.document_id
          WHERE l.tax_rate_id IS NOT NULL
            AND d.issue_date BETWEEN $from AND $to
            AND (d.voided_on IS NULL OR d.voided_on > $to)
          GROUP BY d.kind, l.tax_rate_id ORDER BY d.kind, l.tax_rate_id"""
      .query[TaxActivity]
      .run()
      .toList

}
