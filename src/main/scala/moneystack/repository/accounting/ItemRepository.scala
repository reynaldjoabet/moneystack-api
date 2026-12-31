package moneystack.repository.accounting

import java.time.LocalDate
import java.util.UUID

import moneystack.model.accounting.*
import moneystack.repository.codecs.accounting.given
import moneystack.repository.codecs.given
import resourceserver.infra.PostgresDatabase
import com.augustnagro.magnum.*

/**
  * Item catalogue plus the inventory sub-ledger (stock positions, moves, adjustments).
  */
object ItemRepository {

  private val Columns = SqlLiteral(
    """id, sku, name, kind, sell_price_minor, cost_price_minor,
       income_account_id, expense_account_id, inventory_account_id, active, created_at"""
  )

  /**
    * Inserts the item and, for inventory items, its zero stock position, in the caller's
    * transaction. `None` when the SKU is taken, also by a request at the same moment (the unique
    * key decides).
    */
  def create(item: Item)(using DbTx): Option[Item] =
    sql"INSERT INTO accounting.items ($Columns) VALUES ($item) ON CONFLICT (sku) DO NOTHING RETURNING $Columns"
      .returning[Item]
      .run()
      .headOption
      .map { savedItem =>
        if (item.kind == ItemKind.Inventory) {
          val _ = sql"INSERT INTO accounting.item_stock (item_id) VALUES (${item.id})".update.run()
        }
        savedItem
      }

  def list(using DbCon): List[Item] =
    sql"SELECT $Columns FROM accounting.items ORDER BY sku".query[Item].run().toList

  def setActive(itemId: ItemId, active: Boolean)(using DbCon): Option[Item] =
    sql"UPDATE accounting.items SET active = $active WHERE id = $itemId RETURNING $Columns"
      .returning[Item]
      .run()
      .headOption

  /**
    * Locks the positions in id order, so concurrent postings can't deadlock, and answers them.
    */
  def lockStock(itemIds: List[ItemId])(using DbTx): Map[ItemId, Stock] = {
    val distinct = itemIds.distinct
    sql"""SELECT item_id, quantity, value_minor FROM accounting.item_stock WHERE item_id = ANY($distinct)
          ORDER BY item_id FOR NO KEY UPDATE""".query[Stock].run().map(s => s.itemId -> s).toMap
  }

  /**
    * Records `inventoryMove` and sets the position to `afterStock`.
    */
  def move(inventoryMove: InventoryMove, afterStock: Stock)(using DbTx): Unit = {
    val _ =
      sql"""INSERT INTO accounting.inventory_moves (item_id, move_date, quantity, value_minor, source, source_id)
                  VALUES ($inventoryMove)""".update.run()
    PostgresDatabase.expectOneRow(
      sql"UPDATE accounting.item_stock SET quantity = ${afterStock.quantity}, value_minor = ${afterStock.valueMinor} WHERE item_id = ${afterStock.itemId}".update
        .run()
    )
  }

  def movesFor(journalSource: JournalSource, sourceId: UUID)(using DbCon): List[InventoryMove] =
    sql"""SELECT item_id, move_date, quantity, value_minor, source, source_id FROM accounting.inventory_moves
          WHERE source = $journalSource AND source_id = $sourceId ORDER BY id"""
      .query[InventoryMove]
      .run()
      .toList

  private val AdjustmentColumns =
    SqlLiteral("id, item_id, adjust_date, quantity, value_minor, account_id, reason, entry_id, created_by, created_at")

  /**
    * Answers the adjustment as it was saved.
    */
  def insertAdjustment(adjustment: InventoryAdjustment)(using DbTx): InventoryAdjustment =
    sql"INSERT INTO accounting.inventory_adjustments ($AdjustmentColumns) VALUES ($adjustment) RETURNING $AdjustmentColumns"
      .returning[InventoryAdjustment]
      .run()
      .head

  def adjustments(limit: Int)(using DbCon): List[InventoryAdjustment] =
    sql"SELECT $AdjustmentColumns FROM accounting.inventory_adjustments ORDER BY adjust_date DESC, created_at DESC LIMIT $limit"
      .query[InventoryAdjustment]
      .run()
      .toList

  /**
    * Quantity and value per item from moves dated on or before `asOf`.
    */
  def valuation(asOf: LocalDate)(using DbCon): List[Stock] =
    sql"""SELECT item_id, SUM(quantity)::numeric(20, 6), SUM(value_minor)::int8
          FROM accounting.inventory_moves WHERE move_date <= $asOf GROUP BY item_id ORDER BY item_id"""
      .query[Stock]
      .run()
      .toList

}
