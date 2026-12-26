package moneystack.accounting.db

import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*

import java.time.LocalDate

/** Invoices and bills. Headers gain only `voided_on` after issue; lines never change. */
object Documents {

  private val Cols = SqlLiteral(
    """id, kind, number, contact_id, issue_date, due_date, currency, exchange_rate, reference, memo,
       subtotal_minor, tax_minor, total_minor, control_base_minor, entry_id, voided_on, created_by, created_at"""
  )
  private val LineCols = SqlLiteral(
    "line_no, item_id, description, quantity, unit_price_minor, account_id, tax_rate_id, tax_bps, amount_minor, tax_minor"
  )
  private val ActiveAllocations =
    SqlLiteral("settlement_allocations a JOIN settlements s ON s.id = a.settlement_id AND s.voided_on IS NULL")

  /** Allocates the next number in `series` inside the caller's transaction (gapless). */
  def nextNumber(series: String)(using DbTx): Long =
    sql"UPDATE document_sequences SET next_value = next_value + 1 WHERE series = $series RETURNING next_value - 1"
      .returning[Long].run().head

  def insert(d: Document, lines: List[DocumentLine])(using DbTx): Unit = {
    val _ = sql"INSERT INTO documents ($Cols) VALUES ($d)".update.run()
    val _ = batchUpdate(lines)(l => sql"INSERT INTO document_lines (document_id, $LineCols) VALUES (${d.id}, $l)".update)
  }

  def find(id: DocumentId)(using DbCon): Option[Document] =
    sql"SELECT $Cols FROM documents WHERE id = $id".query[Document].run().headOption

  def findForUpdate(id: DocumentId)(using DbTx): Option[Document] =
    sql"SELECT $Cols FROM documents WHERE id = $id FOR NO KEY UPDATE".query[Document].run().headOption

  def lines(id: DocumentId)(using DbCon): List[DocumentLine] =
    sql"SELECT $LineCols FROM document_lines WHERE document_id = $id ORDER BY line_no".query[DocumentLine].run().toList

  /** Amount and document-rate base already settled by non-voided settlements. */
  def paid(id: DocumentId)(using DbCon): (Long, Long) =
    sql"""SELECT COALESCE(SUM(a.amount_minor), 0)::int8, COALESCE(SUM(a.document_base_minor), 0)::int8
          FROM $ActiveAllocations WHERE a.document_id = $id""".query[(Long, Long)].run().head

  def list(kind: DocumentKind, from: LocalDate, to: LocalDate, contact: Option[ContactId], limit: Int)(using
      DbCon
  ): List[(Document, Long)] = {
    val byContact: Frag = contact.fold(sql"")(c => sql"AND contact_id = $c")
    sql"""SELECT $Cols,
                 (SELECT COALESCE(SUM(a.amount_minor), 0)::int8 FROM $ActiveAllocations WHERE a.document_id = documents.id)
          FROM documents
          WHERE kind = $kind AND issue_date BETWEEN $from AND $to $byContact
          ORDER BY issue_date DESC, number DESC LIMIT $limit""".query[(Document, Long)].run().toList
  }

  def markVoided(id: DocumentId, on: LocalDate)(using DbTx): Unit =
    Db.expectOne(sql"UPDATE documents SET voided_on = $on WHERE id = $id".update.run())

  /** Documents open on `asOf`: settlements count once dated on or before it and not voided by then; same for documents. */
  def openItems(kind: DocumentKind, asOf: LocalDate)(using DbCon): List[OpenItem] = {
    val settledAsOf: Frag =
      sql"""FROM settlement_allocations a JOIN settlements s ON s.id = a.settlement_id
            WHERE a.document_id = d.id AND s.settle_date <= $asOf AND (s.voided_on IS NULL OR s.voided_on > $asOf)"""
    sql"""SELECT d.id, d.number, d.contact_id, d.issue_date, d.due_date, d.currency, d.total_minor,
                 COALESCE((SELECT SUM(a.amount_minor) $settledAsOf), 0)::int8,
                 d.control_base_minor,
                 COALESCE((SELECT SUM(a.document_base_minor) $settledAsOf), 0)::int8
          FROM documents d
          WHERE d.kind = $kind AND d.issue_date <= $asOf AND (d.voided_on IS NULL OR d.voided_on > $asOf)
          ORDER BY d.due_date, d.number""".query[OpenItem].run().toList
  }

  def taxActivity(from: LocalDate, to: LocalDate)(using DbCon): List[TaxActivity] =
    sql"""SELECT d.kind, l.tax_rate_id,
                 SUM(ROUND(l.amount_minor * d.exchange_rate))::int8,
                 SUM(ROUND(l.tax_minor * d.exchange_rate))::int8
          FROM document_lines l JOIN documents d ON d.id = l.document_id
          WHERE l.tax_rate_id IS NOT NULL
            AND d.issue_date BETWEEN $from AND $to
            AND (d.voided_on IS NULL OR d.voided_on > $to)
          GROUP BY d.kind, l.tax_rate_id ORDER BY d.kind, l.tax_rate_id""".query[TaxActivity].run().toList
}
