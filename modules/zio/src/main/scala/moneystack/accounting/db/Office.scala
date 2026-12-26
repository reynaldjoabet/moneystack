package moneystack.accounting.db

import moneystack.domain.Body
import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*

import java.time.{Instant, LocalDate}

/** A ledger line on an account, raw, for reconciliation. */
final case class AccountLine(
    entryId: JournalEntryId,
    lineNo: Int,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[Body],
    side: Side,
    amountMinor: Long,
    baseAmountMinor: Long,
    cleared: Boolean
) derives DbCodec

/** Document drafts, history and recurring templates, and bank reconciliations. */
object Office {

  private val DraftCols = SqlLiteral("id, kind, contact_id, payload, created_by, created_at, updated_at")

  def saveDraft(d: Draft)(using DbCon): Draft =
    sql"""INSERT INTO document_drafts ($DraftCols) VALUES ($d)
          ON CONFLICT (id) DO UPDATE SET contact_id = EXCLUDED.contact_id, payload = EXCLUDED.payload, updated_at = EXCLUDED.updated_at
          RETURNING $DraftCols""".returning[Draft].run().head

  def drafts(kind: DocumentKind)(using DbCon): List[Draft] =
    sql"SELECT $DraftCols FROM document_drafts WHERE kind = $kind ORDER BY updated_at DESC".query[Draft].run().toList

  def findDraft(id: DraftId)(using DbCon): Option[Draft] =
    sql"SELECT $DraftCols FROM document_drafts WHERE id = $id".query[Draft].run().headOption

  def deleteDraft(id: DraftId)(using DbCon): Boolean =
    sql"DELETE FROM document_drafts WHERE id = $id".update.run() > 0

  def addEvent(e: DocumentEvent)(using DbCon): Unit = {
    val _ = sql"INSERT INTO document_events (document_id, kind, note, by_user, at) VALUES ($e)".update.run()
  }

  def events(document: DocumentId)(using DbCon): List[DocumentEvent] =
    sql"SELECT document_id, kind, note, by_user, at FROM document_events WHERE document_id = $document ORDER BY at, id"
      .query[DocumentEvent].run().toList

  private val RecurringCols = SqlLiteral(
    "id, kind, contact_id, payload, every, every_n, start_date, end_date, max_occurrences, next_index, active, created_by, created_at"
  )

  def createRecurring(r: Recurring)(using DbCon): Recurring =
    sql"INSERT INTO recurring_documents ($RecurringCols) VALUES ($r) RETURNING $RecurringCols".returning[Recurring].run().head

  def recurring(using DbCon): List[Recurring] =
    sql"SELECT $RecurringCols FROM recurring_documents ORDER BY created_at".query[Recurring].run().toList

  def setRecurringActive(id: RecurringId, active: Boolean)(using DbCon): Option[Recurring] =
    sql"UPDATE recurring_documents SET active = $active WHERE id = $id RETURNING $RecurringCols".returning[Recurring].run().headOption

  /**
   * Locks an active template and answers the occurrence it issues next. Runs that overlap wait here, and the later one
   * then sees the index the earlier one moved on to.
   */
  def nextIndexForUpdate(id: RecurringId)(using DbTx): Option[Int] =
    sql"SELECT next_index FROM recurring_documents WHERE id = $id AND active FOR NO KEY UPDATE".query[Int].run().headOption

  /** Records that occurrence `n` was issued as `document` and moves the template on; the template must be locked. */
  def recordRun(id: RecurringId, n: Int, document: DocumentId)(using DbTx): Unit = {
    val next = n + 1
    val _    = sql"INSERT INTO recurring_runs (recurring_id, occurrence, document_id) VALUES ($id, $n, $document)".update.run()
    Db.expectOne(sql"UPDATE recurring_documents SET next_index = $next WHERE id = $id AND next_index = $n".update.run())
  }

  private val ReconCols =
    SqlLiteral("id, account_id, period_start, period_end, opening_minor, closing_minor, status, created_by, created_at, closed_at")

  /** `None` when the account already has an open reconciliation, also one started at the same moment. */
  def createReconciliation(r: Reconciliation)(using DbCon): Option[Reconciliation] =
    sql"""INSERT INTO reconciliations ($ReconCols) VALUES ($r)
          ON CONFLICT (account_id) WHERE status = 'open' DO NOTHING RETURNING $ReconCols""".returning[Reconciliation].run().headOption

  def reconciliation(id: ReconciliationId)(using DbCon): Option[Reconciliation] =
    sql"SELECT $ReconCols FROM reconciliations WHERE id = $id".query[Reconciliation].run().headOption

  def reconciliations(account: AccountId)(using DbCon): List[Reconciliation] =
    sql"SELECT $ReconCols FROM reconciliations WHERE account_id = $account ORDER BY period_end DESC".query[Reconciliation].run().toList

  def lastClosed(account: AccountId)(using DbCon): Option[Reconciliation] =
    sql"""SELECT $ReconCols FROM reconciliations WHERE account_id = $account AND status = 'closed'
          ORDER BY period_end DESC, closed_at DESC LIMIT 1""".query[Reconciliation].run().headOption

  /** Lines up to the period end not ticked off elsewhere, with whether this reconciliation ticked them. */
  def accountLines(r: Reconciliation)(using DbCon): List[AccountLine] =
    sql"""SELECT l.entry_id, l.line_no, e.entry_date, e.reference, e.memo, l.side, l.amount_minor, l.base_amount_minor,
                 COALESCE(r.reconciliation_id = ${r.id}, false)
          FROM journal_lines l
            JOIN journal_entries e ON e.id = l.entry_id
            LEFT JOIN reconciled_lines r ON r.entry_id = l.entry_id AND r.line_no = l.line_no
          WHERE l.account_id = ${r.accountId} AND e.entry_date <= ${r.periodEnd}
            AND (r.reconciliation_id IS NULL OR r.reconciliation_id = ${r.id})
          ORDER BY e.entry_date, e.created_at, l.line_no""".query[AccountLine].run().toList

  /** Ticks the lines off, or back on, in one batch. */
  def setCleared(id: ReconciliationId, lines: List[(JournalEntryId, Int)], cleared: Boolean)(using DbTx): Unit = {
    val _ =
      if (cleared)
        batchUpdate(lines)((e, n) =>
          sql"""INSERT INTO reconciled_lines (reconciliation_id, entry_id, line_no) VALUES ($id, $e, $n)
                ON CONFLICT (entry_id, line_no) DO NOTHING""".update
        )
      else
        batchUpdate(lines)((e, n) =>
          sql"DELETE FROM reconciled_lines WHERE reconciliation_id = $id AND entry_id = $e AND line_no = $n".update
        )
  }

  /** Closes an open reconciliation; `false` when it isn't open any more. */
  def close(id: ReconciliationId, at: Instant)(using DbCon): Boolean =
    sql"UPDATE reconciliations SET status = 'closed', closed_at = $at WHERE id = $id AND status = 'open'".update.run() > 0
}
