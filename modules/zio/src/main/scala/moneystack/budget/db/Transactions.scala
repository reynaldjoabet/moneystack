package moneystack.budget.db

import moneystack.domain.UserId
import moneystack.budget.domain.*
import moneystack.budget.db.Codecs.{given, *}
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.time.{Instant, LocalDate}

/**
 * Transactions with their splits. Each method runs on its own connection; `insertIfNew` runs inside a transaction
 * the caller holds, for writes that must commit with other changes.
 */
final class Transactions(xa: TransactorZIO) {

  import Transactions.*

  def insert(t: Transaction): UIO[Transaction] =
    Db.transact(xa) {
      val row = TransactionRow.of(t)
      val _   = sql"INSERT INTO budget.transactions ($Cols) VALUES ($row)".update.run()
      writeSplits(t)
      t
    }

  /** Replaces a transaction and its splits; `None` if it is gone. */
  def replace(t: Transaction): UIO[Option[Transaction]] =
    Db.transact(xa) {
      val row = TransactionRow.of(t)
      val ids = sql"UPDATE budget.transactions SET ($Cols) = ($row) WHERE id = ${t.id} RETURNING id".returning[TransactionId].run()
      ids.headOption.map { _ =>
        writeSplits(t)
        t
      }
    }

  /** Replaces these transactions and their splits in one transaction, in id order so two runs can't deadlock. */
  def replaceAll(ts: List[Transaction]): UIO[Unit] =
    ZIO.unless(ts.isEmpty)(Db.transact(xa)(ts.sortBy(_.id.value).foreach { t =>
      val row = TransactionRow.of(t)
      Db.expectOne(sql"UPDATE budget.transactions SET ($Cols) = ($row) WHERE id = ${t.id}".update.run())
      writeSplits(t)
    })).unit

  /** Transactions touching any of `wallets` (as source or transfer destination). */
  def forWallets(wallets: List[WalletId]): UIO[List[Transaction]] =
    if (wallets.isEmpty) ZIO.succeed(Nil)
    else
      Db.transact(xa) {
        val rows =
          sql"SELECT $Cols FROM budget.transactions t WHERE ${touching(wallets)} ORDER BY tx_date, created_at".query[TransactionRow].run()
        val splits = sql"""SELECT $SplitCols FROM budget.transaction_splits s JOIN budget.transactions t ON t.id = s.transaction_id
                           WHERE ${touching(wallets)} ORDER BY s.transaction_id, s.position""".query[(TransactionId, Split)].run()
        withSplits(rows, splits)
      }

  /** As [[forWallets]], dated `from` to `to` inclusive. */
  def between(wallets: List[WalletId], from: LocalDate, to: LocalDate): UIO[List[Transaction]] =
    if (wallets.isEmpty) ZIO.succeed(Nil)
    else
      Db.transact(xa) {
        val rows = sql"""SELECT $Cols FROM budget.transactions t WHERE ${touching(wallets)} AND t.tx_date BETWEEN $from AND $to
                         ORDER BY tx_date, created_at""".query[TransactionRow].run()
        val splits = sql"""SELECT $SplitCols FROM budget.transaction_splits s JOIN budget.transactions t ON t.id = s.transaction_id
                           WHERE ${touching(wallets)} AND t.tx_date BETWEEN $from AND $to
                           ORDER BY s.transaction_id, s.position""".query[(TransactionId, Split)].run()
        withSplits(rows, splits)
      }

  def find(id: TransactionId): UIO[Option[Transaction]] =
    Db.transact(xa) {
      sql"SELECT $Cols FROM budget.transactions WHERE id = $id".query[TransactionRow].run().headOption.map { row =>
        val splits = sql"""SELECT category_id, amount_minor, note, tags, refund_of FROM budget.transaction_splits
                           WHERE transaction_id = $id ORDER BY position""".query[Split].run()
        row.toTransaction(splits.toList)
      }
    }

  def byIds(ids: List[TransactionId]): UIO[List[Transaction]] =
    if (ids.isEmpty) ZIO.succeed(Nil)
    else Db.transact(xa)(withSplitsOf(sql"SELECT $Cols FROM budget.transactions WHERE id = ANY($ids)".query[TransactionRow].run()))

  /** The newest `limit` transactions in `wallets` that wait for review. */
  def waiting(wallets: List[WalletId], limit: Int): UIO[List[Transaction]] =
    if (wallets.isEmpty) ZIO.succeed(Nil)
    else
      Db.transact(xa)(withSplitsOf(
        sql"""SELECT $Cols FROM budget.transactions WHERE needs_review AND wallet_id = ANY($wallets)
              ORDER BY tx_date DESC, created_at DESC, id LIMIT $limit""".query[TransactionRow].run()
      ))

  def waitingCount(wallets: List[WalletId]): UIO[Int] =
    if (wallets.isEmpty) ZIO.succeed(0)
    else
      Db.connect(xa)(
        sql"SELECT count(*)::int4 FROM budget.transactions WHERE needs_review AND wallet_id = ANY($wallets)".query[Int].run().head
      )

  /** Marks those of `ids` that are in `wallets` and wait for review as reviewed; answers how many did. */
  def markReviewed(ids: List[TransactionId], wallets: List[WalletId]): UIO[Int] =
    if (ids.isEmpty || wallets.isEmpty) ZIO.succeed(0)
    else
      Db.connect(xa)(
        sql"UPDATE budget.transactions SET needs_review = false WHERE needs_review AND id = ANY($ids) AND wallet_id = ANY($wallets)"
          .update.run()
      )

  /** Those of `ids` that some refund gives money back for. */
  def refundedAmong(ids: List[TransactionId]): UIO[Set[TransactionId]] =
    if (ids.isEmpty) ZIO.succeed(Set.empty)
    else
      Db.connect(xa)(
        sql"""SELECT refund_of FROM budget.transactions WHERE refund_of = ANY($ids)
              UNION SELECT refund_of FROM budget.transaction_splits WHERE refund_of = ANY($ids)""".query[TransactionId].run().toSet
      )

  /**
   * Replaces `expense` with `transfer` and deletes `income`, its other side. False, changing nothing, if either has
   * changed since it was read, for example linked by another request. The income always goes first, so that two
   * requests sharing a transaction wait for each other rather than deadlock.
   */
  def linkTransfer(expense: Transaction, income: Transaction, transfer: Transaction): UIO[Boolean] =
    Db.transactE(xa) {
      val row     = TransactionRow.of(transfer)
      val deleted = sql"""DELETE FROM budget.transactions WHERE id = ${income.id} AND kind = 'income'
                          AND wallet_id = ${income.walletId} AND amount_minor = ${income.amountMinor}""".update.run()
      val linked = if (deleted == 1) sql"""UPDATE budget.transactions SET ($Cols) = ($row) WHERE id = ${expense.id} AND kind = 'expense'
                                            AND wallet_id = ${expense.walletId} AND amount_minor = ${expense.amountMinor}""".update.run()
      else 0
      Either.cond(linked == 1, (), ())
    }.isSuccess

  /** Records that these (expense, income) pairs are not one transfer; answers how many are new. */
  def reject(owner: UserId, pairs: List[(TransactionId, TransactionId)], at: Instant): UIO[Int] =
    if (pairs.isEmpty) ZIO.succeed(0)
    else {
      val (expenses, incomes) = pairs.unzip
      Db.connect(xa)(
        sql"""INSERT INTO budget.transfer_rejections (expense_id, income_id, owner_id, created_at)
              SELECT p.expense_id, p.income_id, $owner, $at FROM unnest($expenses, $incomes) AS p(expense_id, income_id)
              ON CONFLICT DO NOTHING""".update.run()
      )
    }

  /** `owner`'s rejected (expense, income) pairs, newest first. */
  def rejected(owner: UserId, limit: Int): UIO[List[(TransactionId, TransactionId, Instant)]] =
    Db.connect(xa)(
      sql"""SELECT expense_id, income_id, created_at FROM budget.transfer_rejections WHERE owner_id = $owner
            ORDER BY created_at DESC, expense_id, income_id LIMIT $limit""".query[(TransactionId, TransactionId, Instant)].run().toList
    )

  /** Lets the pair be suggested again; false if it wasn't rejected. */
  def unreject(owner: UserId, expense: TransactionId, income: TransactionId): UIO[Boolean] =
    Db.connect(xa)(
      sql"DELETE FROM budget.transfer_rejections WHERE expense_id = $expense AND income_id = $income AND owner_id = $owner".update.run() > 0
    )

  /** What transactions dated up to `asOf` moved in or out of each of `wallets`: the SQL form of `Reports.effects`. */
  def moved(wallets: List[WalletId], asOf: LocalDate): UIO[Map[WalletId, Long]] =
    if (wallets.isEmpty) ZIO.succeed(Map.empty)
    else
      Db.connect(xa)(
        sql"""SELECT wallet, sum(delta)::int8 FROM (
                SELECT wallet_id AS wallet, CASE kind WHEN 'income' THEN amount_minor ELSE -amount_minor END AS delta
                FROM budget.transactions WHERE wallet_id = ANY($wallets) AND tx_date <= $asOf
                UNION ALL
                SELECT to_wallet_id, coalesce(to_amount_minor, amount_minor)
                FROM budget.transactions WHERE to_wallet_id = ANY($wallets) AND tx_date <= $asOf
              ) AS movements GROUP BY wallet""".query[(WalletId, Long)].run().toMap
      )

  /** As [[moved]], per day, for every day up to `asOf` on which something moved. */
  def movedByDay(wallets: List[WalletId], asOf: LocalDate): UIO[List[(WalletId, LocalDate, Long)]] =
    if (wallets.isEmpty) ZIO.succeed(Nil)
    else
      Db.connect(xa)(
        sql"""SELECT wallet, day, sum(delta)::int8 FROM (
                SELECT wallet_id AS wallet, tx_date AS day, CASE kind WHEN 'income' THEN amount_minor ELSE -amount_minor END AS delta
                FROM budget.transactions WHERE wallet_id = ANY($wallets) AND tx_date <= $asOf
                UNION ALL
                SELECT to_wallet_id, tx_date, coalesce(to_amount_minor, amount_minor)
                FROM budget.transactions WHERE to_wallet_id = ANY($wallets) AND tx_date <= $asOf
              ) AS movements GROUP BY wallet, day ORDER BY day, wallet""".query[(WalletId, LocalDate, Long)].run().toList
      )

  /** Sets `exclude_from_stats` on those of `ids` that are in `wallets`; answers how many changed. */
  def setExcludeFromStats(ids: List[TransactionId], wallets: List[WalletId], excluded: Boolean): UIO[Int] =
    if (ids.isEmpty || wallets.isEmpty) ZIO.succeed(0)
    else
      Db.connect(xa)(
        sql"""UPDATE budget.transactions SET exclude_from_stats = $excluded
              WHERE id = ANY($ids) AND wallet_id = ANY($wallets)""".update.run()
      )

  /** The days on which `user` recorded a transaction touching `wallets`. */
  def loggedDays(wallets: List[WalletId], user: UserId): UIO[Set[LocalDate]] =
    if (wallets.isEmpty) ZIO.succeed(Set.empty)
    else
      Db.connect(xa)(
        sql"SELECT DISTINCT t.tx_date FROM budget.transactions t WHERE t.created_by = $user AND ${touching(wallets)}"
          .query[LocalDate].run().toSet
      )

  /** The import keys already recorded in `wallet`, also as the receiving side of a transfer, for de-duplicating a CSV import. */
  def importKeys(wallet: WalletId): UIO[Set[String]] =
    Db.connect(xa)(
      sql"""SELECT import_key FROM budget.transactions WHERE wallet_id = $wallet AND import_key IS NOT NULL
            UNION SELECT to_import_key FROM budget.transactions WHERE to_wallet_id = $wallet AND to_import_key IS NOT NULL"""
        .query[String].run().toSet
    )

  /** Deletes `t`, if it is in one of `wallets`, and keeps a copy in its owner's trash. */
  def trash(t: Transaction, wallets: List[WalletId], at: Instant): UIO[Boolean] =
    if (wallets.isEmpty) ZIO.succeed(false)
    else
      Db.transact(xa) {
        val deleted = sql"DELETE FROM budget.transactions WHERE id = ${t.id} AND wallet_id = ANY($wallets)".update.run()
        deleted > 0 && {
          given DbCodec[Transaction] = transactionJson
          val _                      = sql"""INSERT INTO budget.transaction_trash (id, owner_id, wallet_id, data, deleted_at)
                        VALUES (${t.id}, ${t.ownerId}, ${t.walletId}, $t::jsonb, $at)""".update.run()
          true
        }
      }

  /** The owner's most recently deleted transactions, at most [[Transactions.TrashLimit]]. */
  def trashed(owner: UserId): UIO[List[TrashedTransaction]] =
    Db.connect(xa)(
      sql"""SELECT data::text, deleted_at FROM budget.transaction_trash WHERE owner_id = $owner
            ORDER BY deleted_at DESC, id LIMIT $TrashLimit""".query[TrashedTransaction].run().toList
    )

  def trashedOne(owner: UserId, id: TransactionId): UIO[Option[TrashedTransaction]] =
    Db.connect(xa)(
      sql"SELECT data::text, deleted_at FROM budget.transaction_trash WHERE owner_id = $owner AND id = $id"
        .query[TrashedTransaction].run().headOption
    )

  /**
   * Puts `t` back and takes it out of the trash; `None` if something now in its place (same id, import key or
   * schedule occurrence) prevents it.
   */
  def restore(t: Transaction): UIO[Option[Transaction]] =
    Db.transact(xa) {
      insertIfNew(t).map { restored =>
        Db.expectOne(sql"DELETE FROM budget.transaction_trash WHERE owner_id = ${t.ownerId} AND id = ${t.id}".update.run())
        restored
      }
    }

  /** Removes `owner`'s trash deleted before `before`. */
  def purgeTrash(owner: UserId, before: Instant): UIO[Int] =
    Db.connect(xa)(sql"DELETE FROM budget.transaction_trash WHERE owner_id = $owner AND deleted_at < $before".update.run())
}

object Transactions {

  /** Most trashed transactions listed. */
  val TrashLimit = 500

  /** In the order of [[Codecs.TransactionRow]]'s fields. */
  private val Cols = SqlLiteral(
    """id, owner_id, wallet_id, kind, amount_minor, tx_date, title, note, category_id, category_source, payee_id, tags,
       to_wallet_id, to_amount_minor, refund_of, objective_id, schedule_id, due_date, excluded_budgets, import_key,
       created_by, created_at, exclude_from_stats, needs_review, to_import_key"""
  )

  private val SplitCols = SqlLiteral("s.transaction_id, s.category_id, s.amount_minor, s.note, s.tags, s.refund_of")

  /** Transactions `t` touching one of `wallets`. Splits are matched by joining on this too, not by listing ids. */
  private def touching(wallets: List[WalletId]): Frag =
    sql"(t.wallet_id = ANY($wallets) OR t.to_wallet_id = ANY($wallets))"

  private def withSplits(rows: Vector[TransactionRow], splits: Vector[(TransactionId, Split)]): List[Transaction] = {
    val byTx = splits.groupMap(_._1)(_._2)
    rows.toList.map(r => r.toTransaction(byTx.get(r.id).fold(Nil)(_.toList)))
  }

  private def withSplitsOf(rows: Vector[TransactionRow])(using DbCon): List[Transaction] = {
    val ids = rows.map(_.id).toList
    withSplits(
      rows,
      sql"SELECT $SplitCols FROM budget.transaction_splits s WHERE s.transaction_id = ANY($ids) ORDER BY s.transaction_id, s.position"
        .query[(TransactionId, Split)].run()
    )
  }

  private def writeSplits(t: Transaction)(using DbCon): Unit = {
    val _ = sql"DELETE FROM budget.transaction_splits WHERE transaction_id = ${t.id}".update.run()
    t.splits.zipWithIndex.foreach { (sp, i) =>
      val position = i + 1
      sql"""INSERT INTO budget.transaction_splits (transaction_id, position, category_id, amount_minor, note, tags, refund_of)
            VALUES (${t.id}, $position, $sp)""".update.run()
    }
  }

  /**
   * Inserts `t` unless the schedule occurrence or import key is already recorded; `None` if it was. Runs in the
   * caller's transaction, so its splits commit with it.
   */
  def insertIfNew(t: Transaction)(using DbTx): Option[Transaction] = {
    val row = TransactionRow.of(t)
    sql"INSERT INTO budget.transactions ($Cols) VALUES ($row) ON CONFLICT DO NOTHING RETURNING id"
      .returning[TransactionId].run().headOption.map { _ =>
        writeSplits(t)
        t
      }
  }

  val layer: URLayer[TransactorZIO, Transactions] = ZLayer.derive[Transactions]
}
