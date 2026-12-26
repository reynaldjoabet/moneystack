package moneystack.portfolio.db

import moneystack.domain.*
import moneystack.portfolio.domain.*
import moneystack.portfolio.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Investment accounts and the balance snapshots of balance-tracked ones. Reads are scoped to an owner. */
final class Accounts(xa: TransactorZIO) {

  private val Cols = SqlLiteral("id, owner_id, name, kind, tracking, currency, account_group, active, created_at")

  def create(a: InvestmentAccount): UIO[InvestmentAccount] =
    Db.connect(xa)(sql"INSERT INTO portfolio.accounts ($Cols) VALUES ($a) RETURNING $Cols".returning[InvestmentAccount].run().head)

  def list(owner: UserId): UIO[List[InvestmentAccount]] =
    Db.connect(xa)(sql"SELECT $Cols FROM portfolio.accounts WHERE owner_id = $owner ORDER BY name".query[InvestmentAccount].run().toList)

  def setActive(owner: UserId, id: InvestmentAccountId, active: Boolean): UIO[Option[InvestmentAccount]] =
    Db.connect(xa)(
      sql"UPDATE portfolio.accounts SET active = $active WHERE id = $id AND owner_id = $owner RETURNING $Cols"
        .returning[InvestmentAccount].run().headOption
    )

  def upsertSnapshot(s: BalanceSnapshot): UIO[Unit] =
    Db.connect(xa)(
      sql"""INSERT INTO portfolio.balance_snapshots (account_id, snapshot_date, balance, invested) VALUES ($s)
            ON CONFLICT (account_id, snapshot_date) DO UPDATE SET balance = EXCLUDED.balance, invested = EXCLUDED.invested""".update.run()
    ).unit

  def snapshots(ids: List[InvestmentAccountId]): UIO[List[BalanceSnapshot]] =
    if (ids.isEmpty) ZIO.succeed(Nil)
    else
      Db.connect(xa)(
        sql"""SELECT account_id, snapshot_date, balance, invested FROM portfolio.balance_snapshots
              WHERE account_id = ANY($ids) ORDER BY snapshot_date""".query[BalanceSnapshot].run().toList
      )
}

object Accounts {
  val layer: URLayer[TransactorZIO, Accounts] = ZLayer.derive[Accounts]
}
