package moneystack.budget.db

import moneystack.domain.*
import moneystack.budget.domain.*

import cats.effect.*
import cats.syntax.all.*
import skunk.{Command, Query, Session}
import skunk.implicits.*

import java.time.Instant

/** CSV import history: what each import added, so it can be undone. */
trait Imports[F[_]] {

  /**
   * Inserts those of `txs` not already recorded (by import key) and, if any were, records them as import `id` of
   * `rows` rows, all in one transaction. `None` when every row was already there.
   */
  def record(id: ImportId, owner: UserId, wallet: WalletId, rows: Int, txs: List[Transaction], at: Instant): F[Option[ImportRecord]]
  def list(owner: UserId): F[List[ImportRecord]]

  /** Deletes the transactions import `id` added that are still there, then the import; `None` if `owner` has no such import. */
  def undo(owner: UserId, id: ImportId): F[Option[Int]]
}

object Imports {

  import Codecs.{
    importId as importIdC, importRecord as recordC, instant as instantC, transactionId as txIdC, userId as userIdC, walletId as walletIdC
  }
  import skunk.codec.all.int4

  /** Most imports listed. */
  val ListLimit = 200

  def make[F[_]: Concurrent](pool: Resource[F, Session[F]], transactions: Transactions[F]): Imports[F] = new Imports[F] {

    def record(id: ImportId, owner: UserId, wallet: WalletId, rows: Int, txs: List[Transaction], at: Instant): F[Option[ImportRecord]] =
      pool.use(s =>
        s.transaction.use { _ =>
          txs.traverse(transactions.insertIfNewIn(s, _)).map(_.flatten).flatMap { added =>
            if (added.isEmpty) Concurrent[F].pure(None)
            else {
              val rec = ImportRecord(id, wallet, rows, added.size, rows - added.size, added.size, at)
              s.prepare(Q.insert).flatMap(_.execute((id, owner, wallet, rows, added.size, rows - added.size, at))) *>
                s.prepare(Q.link).flatMap(pc => added.traverse_(t => pc.execute((id, t.id)))).as(Some(rec))
            }
          }
        }
      )

    def list(owner: UserId): F[List[ImportRecord]] =
      pool.use(_.prepare(Q.list).flatMap(_.stream(owner, 64).compile.toList))

    def undo(owner: UserId, id: ImportId): F[Option[Int]] =
      pool.use(s =>
        s.transaction.use { _ =>
          s.prepare(Q.lock).flatMap(_.option((id, owner))).flatMap(_.traverse { _ =>
            s.prepare(Q.deleteAdded).flatMap(_.execute(id)).map {
              case skunk.data.Completion.Delete(n) => n
              case _                               => 0
            } <* s.prepare(Q.delete).flatMap(_.execute(id))
          })
        }
      )
  }

  private object Q {

    val insert: Command[(ImportId, UserId, WalletId, Int, Int, Int, Instant)] =
      sql"""INSERT INTO budget.imports (id, owner_id, wallet_id, rows, imported, duplicates, created_at)
            VALUES ($importIdC, $userIdC, $walletIdC, $int4, $int4, $int4, $instantC)""".command

    val link: Command[(ImportId, TransactionId)] =
      sql"INSERT INTO budget.import_transactions (import_id, transaction_id) VALUES ($importIdC, $txIdC)".command

    val list: Query[UserId, ImportRecord] =
      sql"""SELECT i.id, i.wallet_id, i.rows, i.imported, i.duplicates,
                   (SELECT count(*) FROM budget.import_transactions x WHERE x.import_id = i.id)::int4, i.created_at
            FROM budget.imports i WHERE i.owner_id = $userIdC ORDER BY i.created_at DESC LIMIT #${ListLimit.toString}""".query(recordC)

    val lock: Query[(ImportId, UserId), ImportId] =
      // FOR UPDATE, not FOR NO KEY UPDATE: the undo deletes this row.
      sql"SELECT id FROM budget.imports WHERE id = $importIdC AND owner_id = $userIdC FOR UPDATE".query(importIdC)

    /** The import's wallet is checked too, though its owner is the import's owner already. It is the receiving one for an imported
      * income that became a transfer.
      */
    val deleteAdded: Command[ImportId] =
      sql"""DELETE FROM budget.transactions t USING budget.import_transactions x, budget.imports i
            WHERE x.transaction_id = t.id AND x.import_id = i.id AND i.wallet_id IN (t.wallet_id, t.to_wallet_id)
              AND i.id = $importIdC""".command

    val delete: Command[ImportId] = sql"DELETE FROM budget.imports WHERE id = $importIdC".command
  }
}
