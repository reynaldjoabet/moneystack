package moneystack.budget.db

import moneystack.domain.UserId
import moneystack.budget.domain.*
import moneystack.platform.Db

import cats.data.EitherT
import cats.effect.*
import cats.syntax.all.*
import skunk.{Command, Query, Session}
import skunk.implicits.*

import java.time.{Instant, LocalDate}

/** Transactions with their splits. Writes that must commit with other changes take a session. */
trait Transactions[F[_]] {
  def insert(t: Transaction): F[Transaction]

  /** Inserts unless the schedule occurrence or import key is already recorded; `None` if it was. */
  def insertIfNewIn(s: Session[F], t: Transaction): F[Option[Transaction]]
  def replace(t: Transaction): F[Option[Transaction]]

  /** Transactions touching any of `wallets` (as source or transfer destination). */
  def forWallets(wallets: List[WalletId]): F[List[Transaction]]

  /** As [[forWallets]], dated `from` to `to` inclusive. */
  def between(wallets: List[WalletId], from: LocalDate, to: LocalDate): F[List[Transaction]]

  def find(id: TransactionId): F[Option[Transaction]]

  /** Replaces these transactions and their splits in one transaction, in id order so two runs can't deadlock. */
  def replaceAll(ts: List[Transaction]): F[Unit]

  def byIds(ids: List[TransactionId]): F[List[Transaction]]

  /** The newest `limit` transactions in `wallets` that wait for review. */
  def waiting(wallets: List[WalletId], limit: Int): F[List[Transaction]]
  def waitingCount(wallets: List[WalletId]): F[Int]

  /** Marks those of `ids` that are in `wallets` and wait for review as reviewed; answers how many did. */
  def markReviewed(ids: List[TransactionId], wallets: List[WalletId]): F[Int]

  /** Those of `ids` that some refund gives money back for. */
  def refundedAmong(ids: List[TransactionId]): F[Set[TransactionId]]

  /**
   * Replaces `expense` with `transfer` and deletes `income`, its other side. False, changing nothing, if either has
   * changed since it was read, for example linked by another request. The income always goes first, so that two
   * requests sharing a transaction wait for each other rather than deadlock.
   */
  def linkTransfer(expense: Transaction, income: Transaction, transfer: Transaction): F[Boolean]

  /** Records that these (expense, income) pairs are not one transfer; answers how many are new. */
  def reject(owner: UserId, pairs: List[(TransactionId, TransactionId)], at: Instant): F[Int]

  /** `owner`'s rejected (expense, income) pairs, newest first. */
  def rejected(owner: UserId, limit: Int): F[List[(TransactionId, TransactionId, Instant)]]

  /** Lets the pair be suggested again; false if it wasn't rejected. */
  def unreject(owner: UserId, expense: TransactionId, income: TransactionId): F[Boolean]

  /** What transactions dated up to `asOf` moved in or out of each of `wallets`. */
  def moved(wallets: List[WalletId], asOf: LocalDate): F[Map[WalletId, Long]]

  /** As [[moved]], per day, for every day up to `asOf` on which something moved. */
  def movedByDay(wallets: List[WalletId], asOf: LocalDate): F[List[(WalletId, LocalDate, Long)]]

  /** Sets `exclude_from_stats` on those of `ids` that are in `wallets`; answers how many changed. */
  def setExcludeFromStats(ids: List[TransactionId], wallets: List[WalletId], excluded: Boolean): F[Int]

  /** The days on which `user` recorded a transaction touching `wallets`. */
  def loggedDays(wallets: List[WalletId], user: UserId): F[Set[LocalDate]]

  /** The import keys already recorded in `wallet`, also as the receiving side of a transfer, for de-duplicating a CSV import. */
  def importKeys(wallet: WalletId): F[Set[String]]

  /** Deletes `t`, if it is in one of `wallets`, and keeps a copy in its owner's trash. */
  def trash(t: Transaction, wallets: List[WalletId], at: Instant): F[Boolean]

  /** The owner's most recently deleted transactions, at most `Transactions.TrashLimit`. */
  def trashed(owner: UserId): F[List[TrashedTransaction]]
  def trashedOne(owner: UserId, id: TransactionId): F[Option[TrashedTransaction]]

  /** Puts `t` back and takes it out of the trash; `None` if something now in its place (same id, import key or schedule occurrence) prevents it. */
  def restore(t: Transaction): F[Option[Transaction]]

  /** Removes `owner`'s trash deleted before `before`. */
  def purgeTrash(owner: UserId, before: Instant): F[Int]
}

object Transactions {

  import Codecs.{
    instant as instantC, split as splitC, transaction as txC, transactionId as txIdC, transactionIds as txIdsC, transactionJson as txJsonC,
    trashed as trashedC,
    userId as userIdC, walletId as walletIdC
  }
  import skunk.codec.all.{bool, date, int4, int8, varchar}

  /** Most trashed transactions listed. */
  val TrashLimit = 500

  def make[F[_]: Concurrent](pool: Resource[F, Session[F]]): Transactions[F] = new Transactions[F] {

    private def writeSplits(s: Session[F], t: Transaction): F[Unit] =
      s.prepare(Q.clearSplits).flatMap(_.execute(t.id)) *>
        s.prepare(Q.insertSplit).flatMap(pc => t.splits.zipWithIndex.traverse_ { case (sp, i) => pc.execute((t.id, i + 1, sp)) })

    def insert(t: Transaction): F[Transaction] =
      pool.use(s => s.transaction.use(_ => s.prepare(Q.insert).flatMap(_.execute(t)) *> writeSplits(s, t).as(t)))

    def insertIfNewIn(s: Session[F], t: Transaction): F[Option[Transaction]] =
      s.prepare(Q.insertIfNew).flatMap(_.option(t)).flatMap {
        case Some(_) => writeSplits(s, t).as(Some(t))
        case None    => Concurrent[F].pure(None)
      }

    def replace(t: Transaction): F[Option[Transaction]] =
      pool.use(s =>
        s.transaction.use { _ =>
          s.prepare(Q.replace).flatMap(_.option(t)).flatMap(_.traverse(_ => writeSplits(s, t).as(t)))
        }
      )

    def replaceAll(ts: List[Transaction]): F[Unit] =
      if (ts.isEmpty) Concurrent[F].unit
      else pool.use(s =>
        s.transaction.use(_ =>
          s.prepare(Q.update).flatMap(pc =>
            ts.sortBy(_.id.value).traverse_(t => pc.execute((t, t.id)).flatMap(Db.expectOne[F]) *> writeSplits(s, t))
          )
        )
      )

    private def changed(c: skunk.data.Completion): Int = c match {
      case skunk.data.Completion.Delete(n) => n
      case skunk.data.Completion.Update(n) => n
      case skunk.data.Completion.Insert(n) => n
      case _                               => 0
    }

    def trash(t: Transaction, wallets: List[WalletId], at: Instant): F[Boolean] =
      if (wallets.isEmpty) Concurrent[F].pure(false)
      else pool.use(s =>
        s.transaction.use { _ =>
          s.prepare(Q.delete(wallets.size)).flatMap(_.execute((t.id, wallets))).map(changed).flatMap { n =>
            if (n == 0) Concurrent[F].pure(false)
            else s.prepare(Q.insertTrash).flatMap(_.execute((t.id, t.ownerId, t.walletId, t, at))).as(true)
          }
        }
      )

    def trashed(owner: UserId): F[List[TrashedTransaction]] =
      pool.use(_.prepare(Q.trashed).flatMap(_.stream(owner, 256).compile.toList))

    def trashedOne(owner: UserId, id: TransactionId): F[Option[TrashedTransaction]] =
      pool.use(_.prepare(Q.trashedOne).flatMap(_.option((owner, id))))

    def restore(t: Transaction): F[Option[Transaction]] =
      pool.use(s =>
        s.transaction.use { _ =>
          insertIfNewIn(s, t).flatTap(_.traverse_(_ => s.prepare(Q.untrash).flatMap(_.execute((t.ownerId, t.id)))))
        }
      )

    def purgeTrash(owner: UserId, before: Instant): F[Int] =
      pool.use(_.prepare(Q.purgeTrash).flatMap(_.execute((owner, before)))).map(changed)

    /** Attaches each transaction's splits. */
    private def withSplits(txs: List[Transaction], splits: List[(TransactionId, Split)]): List[Transaction] = {
      val byTx = splits.groupMap(_._1)(_._2)
      txs.map(t => t.copy(splits = byTx.getOrElse(t.id, Nil)))
    }

    def forWallets(wallets: List[WalletId]): F[List[Transaction]] =
      if (wallets.isEmpty) Concurrent[F].pure(Nil)
      else pool.use { s =>
        val args = (wallets, wallets)
        (
          s.prepare(Q.forWallets(wallets.size)).flatMap(_.stream(args, 512).compile.toList),
          s.prepare(Q.splitsForWallets(wallets.size)).flatMap(_.stream(args, 512).compile.toList)
        ).mapN(withSplits)
      }

    def between(wallets: List[WalletId], from: LocalDate, to: LocalDate): F[List[Transaction]] =
      if (wallets.isEmpty) Concurrent[F].pure(Nil)
      else pool.use { s =>
        val args = (wallets, wallets, from, to)
        (
          s.prepare(Q.between(wallets.size)).flatMap(_.stream(args, 512).compile.toList),
          s.prepare(Q.splitsBetween(wallets.size)).flatMap(_.stream(args, 512).compile.toList)
        ).mapN(withSplits)
      }

    def find(id: TransactionId): F[Option[Transaction]] =
      pool.use { s =>
        s.prepare(Q.byId).flatMap(_.option(id)).flatMap(_.traverse(t =>
          s.prepare(Q.splitsOf).flatMap(_.stream(id, 64).compile.toList).map(sp => t.copy(splits = sp))
        ))
      }

    def byIds(ids: List[TransactionId]): F[List[Transaction]] =
      if (ids.isEmpty) Concurrent[F].pure(Nil)
      else pool.use(s => s.prepare(Q.byIds).flatMap(_.stream(ids, 256).compile.toList).flatMap(attachSplits(s, _)))

    private def attachSplits(s: Session[F], txs: List[Transaction]): F[List[Transaction]] =
      if (txs.isEmpty) Concurrent[F].pure(Nil)
      else s.prepare(Q.splitsByIds).flatMap(_.stream(txs.map(_.id), 256).compile.toList).map(withSplits(txs, _))

    def waiting(wallets: List[WalletId], limit: Int): F[List[Transaction]] =
      if (wallets.isEmpty) Concurrent[F].pure(Nil)
      else pool.use(s =>
        s.prepare(Q.waiting(wallets.size)).flatMap(_.stream((wallets, limit), 256).compile.toList).flatMap(attachSplits(s, _))
      )

    def waitingCount(wallets: List[WalletId]): F[Int] =
      if (wallets.isEmpty) Concurrent[F].pure(0)
      else pool.use(_.prepare(Q.waitingCount(wallets.size)).flatMap(_.unique(wallets)))

    def markReviewed(ids: List[TransactionId], wallets: List[WalletId]): F[Int] =
      if (ids.isEmpty || wallets.isEmpty) Concurrent[F].pure(0)
      else pool.use(_.prepare(Q.markReviewed(wallets.size)).flatMap(_.execute((ids, wallets)))).map(changed)

    def refundedAmong(ids: List[TransactionId]): F[Set[TransactionId]] =
      if (ids.isEmpty) Concurrent[F].pure(Set.empty)
      else pool.use(_.prepare(Q.refundedAmong).flatMap(_.stream((ids, ids), 256).compile.to(Set)))

    def linkTransfer(expense: Transaction, income: Transaction, transfer: Transaction): F[Boolean] =
      new Db[F](pool).txE[Unit, Unit] { s =>
        for {
          deleted <- EitherT.liftF(
            s.prepare(Q.deleteIncome).flatMap(_.execute((income.id, income.walletId, income.amountMinor))).map(changed)
          )
          _      <- EitherT.cond[F](deleted == 1, (), ())
          linked <- EitherT.liftF(
            s.prepare(Q.linkExpense).flatMap(_.execute((transfer, expense.id, expense.walletId, expense.amountMinor))).map(changed)
          )
          _ <- EitherT.cond[F](linked == 1, (), ())
        } yield ()
      }.map(_.isRight)

    def reject(owner: UserId, pairs: List[(TransactionId, TransactionId)], at: Instant): F[Int] =
      if (pairs.isEmpty) Concurrent[F].pure(0)
      else {
        val (expenses, incomes) = pairs.unzip
        pool.use(_.prepare(Q.reject).flatMap(_.execute((owner, at, expenses, incomes)))).map(changed)
      }

    def rejected(owner: UserId, limit: Int): F[List[(TransactionId, TransactionId, Instant)]] =
      pool.use(_.prepare(Q.rejected).flatMap(_.stream((owner, limit), 256).compile.toList))

    def unreject(owner: UserId, expense: TransactionId, income: TransactionId): F[Boolean] =
      pool.use(_.prepare(Q.unreject).flatMap(_.execute((expense, income, owner)))).map(changed(_) > 0)

    def moved(wallets: List[WalletId], asOf: LocalDate): F[Map[WalletId, Long]] =
      if (wallets.isEmpty) Concurrent[F].pure(Map.empty)
      else pool.use(_.prepare(Q.moved(wallets.size)).flatMap(_.stream((wallets, asOf, wallets, asOf), 256).compile.to(Map)))

    def movedByDay(wallets: List[WalletId], asOf: LocalDate): F[List[(WalletId, LocalDate, Long)]] =
      if (wallets.isEmpty) Concurrent[F].pure(Nil)
      else pool.use(_.prepare(Q.movedByDay(wallets.size)).flatMap(_.stream((wallets, asOf, wallets, asOf), 1024).compile.toList))

    def setExcludeFromStats(ids: List[TransactionId], wallets: List[WalletId], excluded: Boolean): F[Int] =
      if (ids.isEmpty || wallets.isEmpty) Concurrent[F].pure(0)
      else pool.use(_.prepare(Q.setExcludeFromStats(ids.size, wallets.size)).flatMap(_.execute((excluded, ids, wallets)))).map {
        case skunk.data.Completion.Update(n) => n
        case _                               => 0
      }

    def loggedDays(wallets: List[WalletId], user: UserId): F[Set[LocalDate]] =
      if (wallets.isEmpty) Concurrent[F].pure(Set.empty)
      else pool.use(_.prepare(Q.loggedDays(wallets.size)).flatMap(_.stream((user, (wallets, wallets)), 1024).compile.to(Set)))

    def importKeys(wallet: WalletId): F[Set[String]] =
      pool.use(_.prepare(Q.importKeys).flatMap(_.stream((wallet, wallet), 1024).compile.to(Set)))
  }

  private object Q {

    private val cols =
      sql"""id, owner_id, wallet_id, kind, amount_minor, tx_date, title, note, category_id, category_source, payee_id, tags,
            to_wallet_id, to_amount_minor, refund_of, objective_id, schedule_id, due_date, excluded_budgets, import_key,
            created_by, created_at, exclude_from_stats, needs_review, to_import_key"""

    val insert: Command[Transaction] = sql"INSERT INTO budget.transactions ($cols) VALUES ${txC.values}".command

    val insertIfNew: Query[Transaction, TransactionId] =
      sql"INSERT INTO budget.transactions ($cols) VALUES ${txC.values} ON CONFLICT DO NOTHING RETURNING id".query(txIdC)

    val replace: Query[Transaction, TransactionId] =
      sql"UPDATE budget.transactions SET ($cols) = ($txC) WHERE id = $txIdC RETURNING id".query(txIdC)
        .contramap[Transaction](t => (t, t.id))

    val update: Command[(Transaction, TransactionId)] =
      sql"UPDATE budget.transactions SET ($cols) = ($txC) WHERE id = $txIdC".command

    def delete(n: Int): Command[(TransactionId, List[WalletId])] =
      sql"DELETE FROM budget.transactions WHERE id = $txIdC AND wallet_id IN (${walletIdC.list(n)})".command

    /** Transactions touching one of `n` wallets. Splits are matched by joining on this too, not by listing transaction ids. */
    private def touching(n: Int) =
      sql"(t.wallet_id IN (${walletIdC.list(n)}) OR t.to_wallet_id IN (${walletIdC.list(n)}))"

    def forWallets(n: Int): Query[(List[WalletId], List[WalletId]), Transaction] =
      sql"SELECT $cols FROM budget.transactions t WHERE ${touching(n)} ORDER BY tx_date, created_at".query(txC)

    def between(n: Int): Query[(List[WalletId], List[WalletId], LocalDate, LocalDate), Transaction] =
      sql"""SELECT $cols FROM budget.transactions t WHERE ${touching(n)} AND t.tx_date BETWEEN $date AND $date
            ORDER BY tx_date, created_at""".query(txC)
        .contramap[(List[WalletId], List[WalletId], LocalDate, LocalDate)] { case (a, b, f, to) => ((a, b), f, to) }

    val byId: Query[TransactionId, Transaction] =
      sql"SELECT $cols FROM budget.transactions WHERE id = $txIdC".query(txC)

    val byIds: Query[List[TransactionId], Transaction] =
      sql"SELECT $cols FROM budget.transactions WHERE id = ANY($txIdsC)".query(txC)

    def waiting(n: Int): Query[(List[WalletId], Int), Transaction] =
      sql"""SELECT $cols FROM budget.transactions WHERE needs_review AND wallet_id IN (${walletIdC.list(n)})
            ORDER BY tx_date DESC, created_at DESC, id LIMIT $int4""".query(txC)

    def waitingCount(n: Int): Query[List[WalletId], Int] =
      sql"SELECT count(*)::int4 FROM budget.transactions WHERE needs_review AND wallet_id IN (${walletIdC.list(n)})".query(int4)

    def markReviewed(n: Int): Command[(List[TransactionId], List[WalletId])] =
      sql"""UPDATE budget.transactions SET needs_review = false
            WHERE needs_review AND id = ANY($txIdsC) AND wallet_id IN (${walletIdC.list(n)})""".command

    val refundedAmong: Query[(List[TransactionId], List[TransactionId]), TransactionId] =
      sql"""SELECT refund_of FROM budget.transactions WHERE refund_of = ANY($txIdsC)
            UNION SELECT refund_of FROM budget.transaction_splits WHERE refund_of = ANY($txIdsC)""".query(txIdC)

    val deleteIncome: Command[(TransactionId, WalletId, Long)] =
      sql"""DELETE FROM budget.transactions
            WHERE id = $txIdC AND kind = 'income' AND wallet_id = $walletIdC AND amount_minor = $int8""".command

    val linkExpense: Command[(Transaction, TransactionId, WalletId, Long)] =
      sql"""UPDATE budget.transactions SET ($cols) = ($txC)
            WHERE id = $txIdC AND kind = 'expense' AND wallet_id = $walletIdC AND amount_minor = $int8""".command

    val reject: Command[(UserId, Instant, List[TransactionId], List[TransactionId])] =
      sql"""INSERT INTO budget.transfer_rejections (expense_id, income_id, owner_id, created_at)
            SELECT p.expense_id, p.income_id, $userIdC, $instantC FROM unnest($txIdsC, $txIdsC) AS p(expense_id, income_id)
            ON CONFLICT DO NOTHING""".command

    val rejected: Query[(UserId, Int), (TransactionId, TransactionId, Instant)] =
      sql"""SELECT expense_id, income_id, created_at FROM budget.transfer_rejections WHERE owner_id = $userIdC
            ORDER BY created_at DESC, expense_id, income_id LIMIT $int4""".query(txIdC *: txIdC *: instantC)

    val unreject: Command[(TransactionId, TransactionId, UserId)] =
      sql"""DELETE FROM budget.transfer_rejections
            WHERE expense_id = $txIdC AND income_id = $txIdC AND owner_id = $userIdC""".command

    /** The SQL form of `Reports.effects`: the two sides of a transfer land in different wallets. */
    def moved(n: Int): Query[(List[WalletId], LocalDate, List[WalletId], LocalDate), (WalletId, Long)] =
      sql"""SELECT wallet, sum(delta)::int8 FROM (
              SELECT wallet_id AS wallet, CASE kind WHEN 'income' THEN amount_minor ELSE -amount_minor END AS delta
              FROM budget.transactions WHERE wallet_id IN (${walletIdC.list(n)}) AND tx_date <= $date
              UNION ALL
              SELECT to_wallet_id, coalesce(to_amount_minor, amount_minor)
              FROM budget.transactions WHERE to_wallet_id IN (${walletIdC.list(n)}) AND tx_date <= $date
            ) AS movements GROUP BY wallet""".query(walletIdC *: int8)

    def movedByDay(n: Int): Query[(List[WalletId], LocalDate, List[WalletId], LocalDate), (WalletId, LocalDate, Long)] =
      sql"""SELECT wallet, day, sum(delta)::int8 FROM (
              SELECT wallet_id AS wallet, tx_date AS day, CASE kind WHEN 'income' THEN amount_minor ELSE -amount_minor END AS delta
              FROM budget.transactions WHERE wallet_id IN (${walletIdC.list(n)}) AND tx_date <= $date
              UNION ALL
              SELECT to_wallet_id, tx_date, coalesce(to_amount_minor, amount_minor)
              FROM budget.transactions WHERE to_wallet_id IN (${walletIdC.list(n)}) AND tx_date <= $date
            ) AS movements GROUP BY wallet, day""".query(walletIdC *: date *: int8)

    def setExcludeFromStats(ids: Int, wallets: Int): Command[(Boolean, List[TransactionId], List[WalletId])] =
      sql"""UPDATE budget.transactions SET exclude_from_stats = $bool
            WHERE id IN (${txIdC.list(ids)}) AND wallet_id IN (${walletIdC.list(wallets)})""".command

    def loggedDays(n: Int): Query[(UserId, (List[WalletId], List[WalletId])), LocalDate] =
      sql"SELECT DISTINCT t.tx_date FROM budget.transactions t WHERE t.created_by = $userIdC AND ${touching(n)}".query(date)

    val insertTrash: Command[(TransactionId, UserId, WalletId, Transaction, Instant)] =
      sql"""INSERT INTO budget.transaction_trash (id, owner_id, wallet_id, data, deleted_at)
            VALUES ($txIdC, $userIdC, $walletIdC, $txJsonC::jsonb, $instantC)""".command

    private val trashCols = sql"data::text, deleted_at"

    val trashed: Query[UserId, TrashedTransaction] =
      sql"""SELECT $trashCols FROM budget.transaction_trash WHERE owner_id = $userIdC
            ORDER BY deleted_at DESC, id LIMIT #${TrashLimit.toString}""".query(trashedC)

    val trashedOne: Query[(UserId, TransactionId), TrashedTransaction] =
      sql"SELECT $trashCols FROM budget.transaction_trash WHERE owner_id = $userIdC AND id = $txIdC".query(trashedC)

    val untrash: Command[(UserId, TransactionId)] =
      sql"DELETE FROM budget.transaction_trash WHERE owner_id = $userIdC AND id = $txIdC".command

    val purgeTrash: Command[(UserId, Instant)] =
      sql"DELETE FROM budget.transaction_trash WHERE owner_id = $userIdC AND deleted_at < $instantC".command

    val importKeys: Query[(WalletId, WalletId), String] =
      sql"""SELECT import_key FROM budget.transactions WHERE wallet_id = $walletIdC AND import_key IS NOT NULL
            UNION SELECT to_import_key FROM budget.transactions WHERE to_wallet_id = $walletIdC AND to_import_key IS NOT NULL"""
        .query(varchar(64))

    val clearSplits: Command[TransactionId] =
      sql"DELETE FROM budget.transaction_splits WHERE transaction_id = $txIdC".command

    val insertSplit: Command[(TransactionId, Int, Split)] =
      sql"""INSERT INTO budget.transaction_splits (transaction_id, position, category_id, amount_minor, note, tags, refund_of)
            VALUES ($txIdC, $int4, $splitC)""".command

    private val splitCols = sql"s.transaction_id, s.category_id, s.amount_minor, s.note, s.tags, s.refund_of"

    def splitsForWallets(n: Int): Query[(List[WalletId], List[WalletId]), (TransactionId, Split)] =
      sql"""SELECT $splitCols FROM budget.transaction_splits s JOIN budget.transactions t ON t.id = s.transaction_id
            WHERE ${touching(n)} ORDER BY s.transaction_id, s.position""".query(txIdC *: splitC)

    def splitsBetween(n: Int): Query[(List[WalletId], List[WalletId], LocalDate, LocalDate), (TransactionId, Split)] =
      sql"""SELECT $splitCols FROM budget.transaction_splits s JOIN budget.transactions t ON t.id = s.transaction_id
            WHERE ${touching(n)} AND t.tx_date BETWEEN $date AND $date ORDER BY s.transaction_id, s.position""".query(txIdC *: splitC)
        .contramap[(List[WalletId], List[WalletId], LocalDate, LocalDate)] { case (a, b, f, to) => ((a, b), f, to) }

    val splitsByIds: Query[List[TransactionId], (TransactionId, Split)] =
      sql"""SELECT $splitCols FROM budget.transaction_splits s WHERE s.transaction_id = ANY($txIdsC)
            ORDER BY s.transaction_id, s.position""".query(txIdC *: splitC)

    val splitsOf: Query[TransactionId, Split] =
      sql"""SELECT category_id, amount_minor, note, tags, refund_of FROM budget.transaction_splits
            WHERE transaction_id = $txIdC ORDER BY position""".query(splitC)
  }
}
