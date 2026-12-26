package moneystack.accounting.db

import moneystack.accounting.domain.*
import moneystack.accounting.db.Codecs.given

import com.augustnagro.magnum.*

object TaxRates {

  private val Cols = SqlLiteral("id, code, name, rate_bps, active, created_at")

  /** `None` when the code is taken, also by a request at the same moment (the unique key decides). */
  def create(t: TaxRate)(using DbCon): Option[TaxRate] =
    sql"INSERT INTO tax_rates ($Cols) VALUES ($t) ON CONFLICT (code) DO NOTHING RETURNING $Cols".returning[TaxRate].run().headOption

  def list(using DbCon): List[TaxRate] = sql"SELECT $Cols FROM tax_rates ORDER BY code".query[TaxRate].run().toList

  def setActive(id: TaxRateId, active: Boolean)(using DbCon): Option[TaxRate] =
    sql"UPDATE tax_rates SET active = $active WHERE id = $id RETURNING $Cols".returning[TaxRate].run().headOption
}
