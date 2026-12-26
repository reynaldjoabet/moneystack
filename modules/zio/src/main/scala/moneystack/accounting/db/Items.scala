package moneystack.accounting.db

import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*

import java.time.LocalDate
import java.util.UUID

/** Item catalogue plus the inventory sub-ledger (stock positions, moves, adjustments). */
object Items {

  private val Cols = SqlLiteral(
    """id, sku, name, kind, sell_price_minor, cost_price_minor,
       income_account_id, expense_account_id, inventory_account_id, active, created_at"""
  )

  /**
   * Inserts the item and, for inventory items, its zero stock position, in the caller's transaction. `None` when the
   * SKU is taken, also by a request at the same moment (the unique key decides).
   */
  def create(i: Item)(using DbTx): Option[Item] =
    sql"INSERT INTO items ($Cols) VALUES ($i) ON CONFLICT (sku) DO NOTHING RETURNING $Cols".returning[Item].run().headOption.map { saved =>
      if (i.kind == ItemKind.Inventory) {
        val _ = sql"INSERT INTO item_stock (item_id) VALUES (${i.id})".update.run()
      }
      saved
    }

  def list(using DbCon): List[Item] = sql"SELECT $Cols FROM items ORDER BY sku".query[Item].run().toList

  def setActive(id: ItemId, active: Boolean)(using DbCon): Option[Item] =
    sql"UPDATE items SET active = $active WHERE id = $id RETURNING $Cols".returning[Item].run().headOption

  /** Locks the positions in id order, so concurrent postings can't deadlock, and answers them. */
  def lockStock(ids: List[ItemId])(using DbTx): Map[ItemId, Stock] = {
    val distinct = ids.distinct
    sql"""SELECT item_id, quantity, value_minor FROM item_stock WHERE item_id = ANY($distinct)
          ORDER BY item_id FOR NO KEY UPDATE""".query[Stock].run().map(s => s.itemId -> s).toMap
  }

  /** Records `m` and sets the position to `after`. */
  def move(m: InventoryMove, after: Stock)(using DbTx): Unit = {
    val _ = sql"""INSERT INTO inventory_moves (item_id, move_date, quantity, value_minor, source, source_id)
                  VALUES ($m)""".update.run()
    Db.expectOne(
      sql"UPDATE item_stock SET quantity = ${after.quantity}, value_minor = ${after.valueMinor} WHERE item_id = ${after.itemId}"
        .update.run()
    )
  }

  def movesFor(source: JournalSource, sourceId: UUID)(using DbCon): List[InventoryMove] =
    sql"""SELECT item_id, move_date, quantity, value_minor, source, source_id FROM inventory_moves
          WHERE source = $source AND source_id = $sourceId ORDER BY id""".query[InventoryMove].run().toList

  private val AdjustmentCols =
    SqlLiteral("id, item_id, adjust_date, quantity, value_minor, account_id, reason, entry_id, created_by, created_at")

  def insertAdjustment(a: InventoryAdjustment)(using DbTx): Unit = {
    val _ = sql"INSERT INTO inventory_adjustments ($AdjustmentCols) VALUES ($a)".update.run()
  }

  def adjustments(limit: Int)(using DbCon): List[InventoryAdjustment] =
    sql"SELECT $AdjustmentCols FROM inventory_adjustments ORDER BY adjust_date DESC, created_at DESC LIMIT $limit"
      .query[InventoryAdjustment].run().toList

  /** Quantity and value per item from moves dated on or before `asOf`. */
  def valuation(asOf: LocalDate)(using DbCon): List[Stock] =
    sql"""SELECT item_id, SUM(quantity)::numeric(20, 6), SUM(value_minor)::int8
          FROM inventory_moves WHERE move_date <= $asOf GROUP BY item_id ORDER BY item_id""".query[Stock].run().toList
}
