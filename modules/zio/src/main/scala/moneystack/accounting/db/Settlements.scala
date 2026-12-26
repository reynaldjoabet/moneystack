package moneystack.accounting.db

import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*

import java.time.LocalDate

/** Customer receipts and vendor payments with their allocations. */
object Settlements {

  private val Cols = SqlLiteral(
    """id, kind, number, contact_id, settle_date, currency, exchange_rate, account_id, reference, memo,
       total_minor, entry_id, fx_entry_id, voided_on, created_by, created_at"""
  )
  private val AllocationCols = SqlLiteral("document_id, amount_minor, base_minor, document_base_minor")

  def insert(st: Settlement, allocations: List[Allocation])(using DbTx): Unit = {
    val _ = sql"INSERT INTO settlements ($Cols) VALUES ($st)".update.run()
    val _ = batchUpdate(allocations)(a =>
      sql"INSERT INTO settlement_allocations (settlement_id, $AllocationCols) VALUES (${st.id}, $a)".update
    )
  }

  def find(id: SettlementId)(using DbCon): Option[SettlementDetails] =
    sql"SELECT $Cols FROM settlements WHERE id = $id".query[Settlement].run().headOption.map(withAllocations)

  def findForUpdate(id: SettlementId)(using DbTx): Option[SettlementDetails] =
    sql"SELECT $Cols FROM settlements WHERE id = $id FOR NO KEY UPDATE".query[Settlement].run().headOption.map(withAllocations)

  private def withAllocations(st: Settlement)(using DbCon): SettlementDetails =
    SettlementDetails(
      st,
      sql"SELECT $AllocationCols FROM settlement_allocations WHERE settlement_id = ${st.id} ORDER BY document_id"
        .query[Allocation].run().toList
    )

  def list(kind: DocumentKind, from: LocalDate, to: LocalDate, limit: Int)(using DbCon): List[Settlement] =
    sql"""SELECT $Cols FROM settlements WHERE kind = $kind AND settle_date BETWEEN $from AND $to
          ORDER BY settle_date DESC, number DESC LIMIT $limit""".query[Settlement].run().toList

  def markVoided(id: SettlementId, on: LocalDate)(using DbTx): Unit =
    Db.expectOne(sql"UPDATE settlements SET voided_on = $on WHERE id = $id".update.run())
}
