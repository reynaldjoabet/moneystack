package moneystack.accounting.db

import moneystack.domain.*
import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.{given, *}

import com.augustnagro.magnum.*

import java.time.LocalDate
import java.util.UUID

/**
 * Append-only journal. The schema rejects UPDATE/DELETE on posted rows and checks at commit that every entry
 * balances in base currency.
 */
object Journals {

  enum Outcome {
    case Posted(entry: JournalEntry)
    case Locked(lock: LedgerLock)
    case Duplicate(existing: JournalEntryId)
  }

  private val HeaderCols = SqlLiteral("id, entry_date, reference, memo, currency, exchange_rate, source, source_id, created_by, created_at")
  private val LineCols   = SqlLiteral("line_no, account_id, side, amount_minor, base_amount_minor, contact_id")
  private val LockCols   = SqlLiteral("lock_through, unlock_from, unlock_to, reason, updated_by, updated_at")

  /** Posts in the caller's transaction, honouring the period lock and `(source, sourceId)` idempotency. */
  def post(e: JournalEntry)(using DbTx): Outcome =
    // FOR SHARE on the lock row serialises postings against lock changes.
    sql"SELECT $LockCols FROM ledger_lock WHERE id FOR SHARE".query[LockRow].run().headOption.flatMap(_.toLock) match {
      case Some(l) if l.locks(e.header.date) => Outcome.Locked(l)
      case _                                 =>
        val h = e.header
        // One statement answers both cases: our new id, or the id already posted for this source (PostgreSQL 19).
        sql"""INSERT INTO journal_entries ($HeaderCols) VALUES ($h)
              ON CONFLICT (source, source_id) DO SELECT
              RETURNING id, old.id IS NULL""".returning[(JournalEntryId, Boolean)].run().head match {
          case (_, true) =>
            val _ = batchUpdate(e.lines)(l => sql"INSERT INTO journal_lines (entry_id, $LineCols) VALUES (${h.id}, $l)".update)
            Outcome.Posted(e)
          case (existing, false) => Outcome.Duplicate(existing)
        }
    }

  def find(id: JournalEntryId)(using DbCon): Option[JournalEntry] =
    sql"SELECT $HeaderCols FROM journal_entries WHERE id = $id".query[JournalHeader].run().headOption.map { h =>
      JournalEntry(h, sql"SELECT $LineCols FROM journal_lines WHERE entry_id = $id ORDER BY line_no".query[PostedLine].run().toList)
    }

  def bySource(source: JournalSource, sourceId: UUID)(using DbCon): Option[JournalEntryId] =
    sql"SELECT id FROM journal_entries WHERE source = $source AND source_id = $sourceId".query[JournalEntryId].run().headOption

  /** The latest `limit` entries in the period, newest first, with their lines. */
  def list(from: LocalDate, to: LocalDate, limit: Int)(using DbCon): List[JournalEntry] = {
    val headers = sql"""SELECT $HeaderCols FROM journal_entries WHERE entry_date BETWEEN $from AND $to
                        ORDER BY entry_date DESC, created_at DESC LIMIT $limit""".query[JournalHeader].run().toList
    val ids   = headers.map(_.id)
    val lines =
      if (ids.isEmpty) Vector.empty
      else
        sql"SELECT entry_id, $LineCols FROM journal_lines WHERE entry_id = ANY($ids) ORDER BY entry_id, line_no"
          .query[(JournalEntryId, PostedLine)].run()
    val byEntry = lines.groupMap(_._1)(_._2)
    headers.map(h => JournalEntry(h, byEntry.getOrElse(h.id, Vector.empty).toList))
  }

  private val Sums = SqlLiteral(
    """SELECT l.account_id,
              COALESCE(SUM(l.base_amount_minor) FILTER (WHERE l.side = 'debit'), 0)::int8,
              COALESCE(SUM(l.base_amount_minor) FILTER (WHERE l.side = 'credit'), 0)::int8
       FROM journal_lines l JOIN journal_entries e ON e.id = l.entry_id"""
  )

  def totalsThrough(to: LocalDate)(using DbCon): List[AccountTotals] =
    sql"$Sums WHERE e.entry_date <= $to GROUP BY l.account_id ORDER BY l.account_id".query[AccountTotals].run().toList

  def totalsBetween(from: LocalDate, to: LocalDate)(using DbCon): List[AccountTotals] =
    sql"$Sums WHERE e.entry_date BETWEEN $from AND $to GROUP BY l.account_id ORDER BY l.account_id".query[AccountTotals].run().toList

  def rows(from: LocalDate, to: LocalDate)(using DbCon): List[LedgerRow] =
    sql"""SELECT e.id, e.entry_date, e.reference, e.memo, l.account_id, l.side, l.base_amount_minor
          FROM journal_lines l JOIN journal_entries e ON e.id = l.entry_id
          WHERE e.entry_date BETWEEN $from AND $to
          ORDER BY e.entry_date, e.created_at, e.id, l.line_no""".query[LedgerRow].run().toList

  /** Net income-account credits per app user (via their contacts), in base currency. */
  def revenueByUser(from: LocalDate, to: LocalDate)(using DbCon): List[(UserId, Long)] =
    sql"""SELECT c.user_id,
                 SUM(CASE WHEN l.side = 'credit' THEN l.base_amount_minor ELSE -l.base_amount_minor END)::int8
          FROM journal_lines l
            JOIN journal_entries e ON e.id = l.entry_id
            JOIN ledger_accounts a ON a.id = l.account_id
            JOIN contacts c ON c.id = l.contact_id
          WHERE a.account_type IN ('income', 'other_income')
            AND c.user_id IS NOT NULL
            AND e.entry_date BETWEEN $from AND $to
          GROUP BY c.user_id ORDER BY c.user_id""".query[(UserId, Long)].run().toList

  def lock(using DbCon): Option[LedgerLock] =
    sql"SELECT $LockCols FROM ledger_lock WHERE id".query[LockRow].run().headOption.flatMap(_.toLock)

  def setLock(l: LedgerLock)(using DbCon): Unit =
    moneystack.platform.Db.expectOne(sql"UPDATE ledger_lock SET ($LockCols) = ($l) WHERE id".update.run())

  def clearLock(using DbCon): Unit =
    moneystack.platform.Db.expectOne(
      sql"""UPDATE ledger_lock SET lock_through = NULL, unlock_from = NULL, unlock_to = NULL,
                   reason = NULL, updated_by = NULL, updated_at = NULL
            WHERE id""".update.run()
    )
}
