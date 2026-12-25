package moneystack.budget.db

import moneystack.domain.*
import moneystack.budget.domain.*
import moneystack.budget.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Wallets and their read-only shares. */
final class Wallets(xa: TransactorZIO) {

  private val Cols  = SqlLiteral("id, owner_id, name, kind, currency, opening_balance_minor, archived, created_at")
  private val WCols = SqlLiteral("w.id, w.owner_id, w.name, w.kind, w.currency, w.opening_balance_minor, w.archived, w.created_at")

  def create(w: Wallet): UIO[Wallet] =
    Db.connect(xa)(sql"INSERT INTO budget.wallets ($Cols) VALUES ($w) RETURNING $Cols".returning[Wallet].run().head)

  def owned(owner: UserId): UIO[List[Wallet]] =
    Db.connect(xa)(sql"SELECT $Cols FROM budget.wallets WHERE owner_id = $owner ORDER BY archived, name".query[Wallet].run().toList)

  /** Wallets other users shared with `user`. */
  def sharedWith(user: UserId): UIO[List[Wallet]] =
    Db.connect(xa)(
      sql"""SELECT $WCols FROM budget.wallets w JOIN budget.wallet_shares s ON s.wallet_id = w.id
            WHERE s.user_id = $user ORDER BY w.name""".query[Wallet].run().toList
    )

  def setArchived(owner: UserId, id: WalletId, archived: Boolean): UIO[Option[Wallet]] =
    Db.connect(xa)(
      sql"UPDATE budget.wallets SET archived = $archived WHERE id = $id AND owner_id = $owner RETURNING $Cols"
        .returning[Wallet].run().headOption
    )

  def share(s: WalletShare): UIO[Unit] =
    Db.connect(xa)(
      sql"""INSERT INTO budget.wallet_shares (wallet_id, user_id, created_at) VALUES ($s)
            ON CONFLICT (wallet_id, user_id) DO NOTHING""".update.run()
    ).unit

  def unshare(walletId: WalletId, user: UserId): UIO[Boolean] =
    Db.connect(xa)(sql"DELETE FROM budget.wallet_shares WHERE wallet_id = $walletId AND user_id = $user".update.run() > 0)

  def shares(owner: UserId): UIO[List[WalletShare]] =
    Db.connect(xa)(
      sql"""SELECT s.wallet_id, s.user_id, s.created_at FROM budget.wallet_shares s
            JOIN budget.wallets w ON w.id = s.wallet_id WHERE w.owner_id = $owner ORDER BY s.created_at""".query[WalletShare].run().toList
    )
}

object Wallets {
  val layer: URLayer[TransactorZIO, Wallets] = ZLayer.derive[Wallets]
}
