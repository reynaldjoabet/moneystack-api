package moneystack.repository.accounting

import java.time.LocalDate

import moneystack.model.accounting.*
import moneystack.repository.accounting.AccountingColumnCodecs.given
import resourceserver.infra.CommonDatabase
import com.augustnagro.magnum.*

/**
  * Customer receipts and vendor payments with their allocations.
  */
object SettlementRepository {

  private val Columns = SqlLiteral(
    """id, kind, number, contact_id, settle_date, currency, exchange_rate, account_id, reference, memo,
       total_minor, entry_id, fx_entry_id, voided_on, created_by, created_at"""
  )

  private val AllocationColumns = SqlLiteral(
    "document_id, amount_minor, base_minor, document_base_minor"
  )

  /**
    * Answers the settlement as it was saved.
    */
  def insert(settlement: Settlement, allocations: List[Allocation])(using DbTx): Settlement = {
    val savedSettlement =
      sql"INSERT INTO accounting.settlements ($Columns) VALUES ($settlement) RETURNING $Columns"
        .returning[Settlement]
        .run()
        .head
    val _ = batchUpdate(allocations)(a =>
      sql"INSERT INTO accounting.settlement_allocations (settlement_id, $AllocationColumns) VALUES (${settlement.id}, $a)".update
    )
    savedSettlement
  }

  def find(settlementId: SettlementId)(using DbCon): Option[SettlementDetails] =
    sql"SELECT $Columns FROM accounting.settlements WHERE id = $settlementId"
      .query[Settlement]
      .run()
      .headOption
      .map(withAllocations)

  def findForUpdate(settlementId: SettlementId)(using DbTx): Option[SettlementDetails] =
    sql"SELECT $Columns FROM accounting.settlements WHERE id = $settlementId FOR NO KEY UPDATE"
      .query[Settlement]
      .run()
      .headOption
      .map(withAllocations)

  private def withAllocations(settlement: Settlement)(using DbCon): SettlementDetails =
    SettlementDetails(
      settlement,
      sql"SELECT $AllocationColumns FROM accounting.settlement_allocations WHERE settlement_id = ${settlement.id} ORDER BY document_id"
        .query[Allocation]
        .run()
        .toList
    )

  def list(documentKind: DocumentKind, from: LocalDate, to: LocalDate, limit: Int)(using
      DbCon
  ): List[Settlement] =
    sql"""SELECT $Columns FROM accounting.settlements WHERE kind = $documentKind AND settle_date BETWEEN $from AND $to
          ORDER BY settle_date DESC, number DESC LIMIT $limit""".query[Settlement].run().toList

  def markVoided(settlementId: SettlementId, on: LocalDate)(using DbTx): Unit =
    CommonDatabase.expectOneRow(
      sql"UPDATE accounting.settlements SET voided_on = $on WHERE id = $settlementId".update.run()
    )

}
