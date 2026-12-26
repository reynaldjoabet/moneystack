package moneystack.portfolio.db

import moneystack.portfolio.domain.*
import moneystack.portfolio.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Activities are user records: editable and deletable, unlike ledger entries. */
final class Activities(xa: TransactorZIO) {

  private val Cols = SqlLiteral(
    """id, account_id, asset_id, kind, activity_date, quantity, unit_price, amount, fee, currency, external,
       counter_account_id, note, import_key, created_at"""
  )

  def insert(a: Activity): UIO[Activity] =
    Db.connect(xa)(sql"INSERT INTO portfolio.activities ($Cols) VALUES ($a) RETURNING $Cols".returning[Activity].run().head)

  /**
   * Inserts the rows whose `(account, import key)` is new, in one batch and one transaction, and answers those
   * inserted. Their ids are new, so reading them back by id finds exactly the inserted ones.
   */
  def insertImported(as: List[Activity]): UIO[List[Activity]] =
    if (as.isEmpty) ZIO.succeed(Nil)
    else
      Db.transact(xa) {
        val _ = batchUpdate(as)(a =>
          sql"""INSERT INTO portfolio.activities ($Cols) VALUES ($a)
                ON CONFLICT (account_id, import_key) DO NOTHING""".update
        )
        val ids = as.map(_.id)
        sql"SELECT $Cols FROM portfolio.activities WHERE id = ANY($ids) ORDER BY activity_date, created_at, id"
          .query[Activity].run().toList
      }

  def replace(a: Activity): UIO[Option[Activity]] =
    Db.connect(xa)(
      sql"""UPDATE portfolio.activities SET ($Cols) = ($a)
            WHERE id = ${a.id} AND account_id = ${a.accountId} RETURNING $Cols""".returning[Activity].run().headOption
    )

  def delete(id: ActivityId, account: InvestmentAccountId): UIO[Boolean] =
    Db.connect(xa)(sql"DELETE FROM portfolio.activities WHERE id = $id AND account_id = $account".update.run() > 0)

  def forAccounts(ids: List[InvestmentAccountId]): UIO[List[Activity]] =
    if (ids.isEmpty) ZIO.succeed(Nil)
    else
      Db.connect(xa)(
        sql"SELECT $Cols FROM portfolio.activities WHERE account_id = ANY($ids) ORDER BY activity_date, created_at, id"
          .query[Activity].run().toList
      )
}

object Activities {
  val layer: URLayer[TransactorZIO, Activities] = ZLayer.derive[Activities]
}
