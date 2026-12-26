package moneystack.budget.db

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.budget.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.time.Instant

/** CSV import history: what each import added, so it can be undone. */
final class Imports(xa: TransactorZIO) {

  /**
   * Inserts those of `txs` not already recorded (by import key) and, if any were, records them as import `id` of
   * `rows` rows, all in one transaction. `None` when every row was already there.
   */
  def record(id: ImportId, owner: UserId, wallet: WalletId, rows: Int, txs: List[Transaction], at: Instant): UIO[Option[ImportRecord]] =
    Db.transact(xa) {
      val added = txs.flatMap(Transactions.insertIfNew)
      Option.when(added.nonEmpty) {
        val duplicates = rows - added.size
        val imported   = added.size
        val _          = sql"""INSERT INTO budget.imports (id, owner_id, wallet_id, rows, imported, duplicates, created_at)
                      VALUES ($id, $owner, $wallet, $rows, $imported, $duplicates, $at)""".update.run()
        val ids = added.map(_.id)
        val _   = sql"""INSERT INTO budget.import_transactions (import_id, transaction_id)
                      SELECT $id, unnest($ids)""".update.run()
        ImportRecord(id, wallet, rows, imported, duplicates, imported, at)
      }
    }

  def list(owner: UserId): UIO[List[ImportRecord]] =
    Db.connect(xa)(
      sql"""SELECT i.id, i.wallet_id, i.rows, i.imported, i.duplicates,
                   (SELECT count(*) FROM budget.import_transactions x WHERE x.import_id = i.id)::int4, i.created_at
            FROM budget.imports i WHERE i.owner_id = $owner ORDER BY i.created_at DESC, i.id LIMIT ${Imports.ListLimit}"""
        .query[ImportRecord].run().toList
    )

  /** Deletes the transactions import `id` added that are still there, then the import; `None` if `owner` has no such import. */
  def undo(owner: UserId, id: ImportId): UIO[Option[Int]] =
    Db.transact(xa) {
      // FOR UPDATE, not FOR NO KEY UPDATE: the undo deletes this row.
      sql"SELECT id FROM budget.imports WHERE id = $id AND owner_id = $owner FOR UPDATE".query[ImportId].run().headOption.map { _ =>
        // The import's wallet is checked too, though its owner is the import's owner already. It is the receiving one
        // for an imported income that became a transfer.
        val deleted = sql"""DELETE FROM budget.transactions t USING budget.import_transactions x, budget.imports i
                            WHERE x.transaction_id = t.id AND x.import_id = i.id AND i.wallet_id IN (t.wallet_id, t.to_wallet_id)
                            AND i.id = $id"""
          .update.run()
        Db.expectOne(sql"DELETE FROM budget.imports WHERE id = $id".update.run())
        deleted
      }
    }
}

object Imports {

  /** Most imports listed. */
  val ListLimit = 200

  val layer: URLayer[TransactorZIO, Imports] = ZLayer.derive[Imports]
}
