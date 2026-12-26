package moneystack.accounting.db

import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.given

import com.augustnagro.magnum.*

/** Chart of accounts. Like every accounting repository, it runs on the caller's connection or transaction. */
object LedgerAccounts {

  private val Cols = SqlLiteral("id, code, name, account_type, currency, parent_id, active, created_at")

  /** `None` when the code is taken, also by a request at the same moment (the unique key decides). */
  def create(a: Account)(using DbCon): Option[Account] =
    sql"INSERT INTO ledger_accounts ($Cols) VALUES ($a) ON CONFLICT (code) DO NOTHING RETURNING $Cols".returning[Account].run().headOption

  /** Inserts unless an account with the same id or code exists. */
  def ensure(a: Account)(using DbCon): Unit = {
    val _ = sql"INSERT INTO ledger_accounts ($Cols) VALUES ($a) ON CONFLICT DO NOTHING".update.run()
  }

  def list(using DbCon): List[Account] =
    sql"SELECT $Cols FROM ledger_accounts ORDER BY code".query[Account].run().toList

  def setActive(id: AccountId, active: Boolean)(using DbCon): Option[Account] =
    sql"UPDATE ledger_accounts SET active = $active WHERE id = $id RETURNING $Cols".returning[Account].run().headOption
}
