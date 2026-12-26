package moneystack.portfolio.db

import moneystack.domain.*
import moneystack.portfolio.domain.*
import moneystack.portfolio.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Property, vehicles and other holdings outside brokerage accounts, plus loans. Scoped to an owner. */
final class BalanceSheet(xa: TransactorZIO) {

  private val AssetCols = SqlLiteral(
    """id, owner_id, kind, name, currency, purchase_price, purchase_date, ownership_bps, acquisition_costs,
       vehicle_class, pace, notes, active, created_at"""
  )

  def createAsset(a: AltAsset): UIO[AltAsset] =
    Db.connect(xa)(sql"INSERT INTO portfolio.alt_assets ($AssetCols) VALUES ($a) RETURNING $AssetCols".returning[AltAsset].run().head)

  def assets(owner: UserId): UIO[List[AltAsset]] =
    Db.connect(xa)(sql"SELECT $AssetCols FROM portfolio.alt_assets WHERE owner_id = $owner ORDER BY name".query[AltAsset].run().toList)

  def setAssetActive(owner: UserId, id: AltAssetId, active: Boolean): UIO[Option[AltAsset]] =
    Db.connect(xa)(
      sql"UPDATE portfolio.alt_assets SET active = $active WHERE id = $id AND owner_id = $owner RETURNING $AssetCols"
        .returning[AltAsset].run().headOption
    )

  def upsertValuation(v: AltValuation): UIO[Unit] =
    Db.connect(xa)(
      sql"""INSERT INTO portfolio.alt_valuations (asset_id, valuation_date, value, source) VALUES ($v)
            ON CONFLICT (asset_id, valuation_date) DO UPDATE SET value = EXCLUDED.value, source = EXCLUDED.source""".update.run()
    ).unit

  def valuations(owner: UserId): UIO[List[AltValuation]] =
    Db.connect(xa)(
      sql"""SELECT v.asset_id, v.valuation_date, v.value, v.source FROM portfolio.alt_valuations v
            JOIN portfolio.alt_assets a ON a.id = v.asset_id WHERE a.owner_id = $owner ORDER BY v.valuation_date"""
        .query[AltValuation].run().toList
    )

  private val LiabilityCols = SqlLiteral(
    """id, owner_id, kind, name, currency, principal, annual_rate, term_months, start_date, extra_monthly_payment,
       secured_by, active, created_at, repayment"""
  )

  def createLiability(l: Liability): UIO[Liability] =
    Db.connect(xa)(
      sql"INSERT INTO portfolio.liabilities ($LiabilityCols) VALUES ($l) RETURNING $LiabilityCols".returning[Liability].run().head
    )

  def liabilities(owner: UserId): UIO[List[Liability]] =
    Db.connect(xa)(
      sql"SELECT $LiabilityCols FROM portfolio.liabilities WHERE owner_id = $owner ORDER BY name".query[Liability].run().toList
    )

  def setLiabilityActive(owner: UserId, id: LiabilityId, active: Boolean): UIO[Option[Liability]] =
    Db.connect(xa)(
      sql"UPDATE portfolio.liabilities SET active = $active WHERE id = $id AND owner_id = $owner RETURNING $LiabilityCols"
        .returning[Liability].run().headOption
    )

  def upsertStatement(s: LiabilityStatement): UIO[Unit] =
    Db.connect(xa)(
      sql"""INSERT INTO portfolio.liability_statements (liability_id, statement_date, balance) VALUES ($s)
            ON CONFLICT (liability_id, statement_date) DO UPDATE SET balance = EXCLUDED.balance""".update.run()
    ).unit

  def statements(owner: UserId): UIO[List[LiabilityStatement]] =
    Db.connect(xa)(
      sql"""SELECT s.liability_id, s.statement_date, s.balance FROM portfolio.liability_statements s
            JOIN portfolio.liabilities l ON l.id = s.liability_id WHERE l.owner_id = $owner ORDER BY s.statement_date"""
        .query[LiabilityStatement].run().toList
    )

  private val PaymentCols = SqlLiteral("id, liability_id, payment_date, principal, interest, fees, created_at")

  def addPayment(p: LoanPayment): UIO[LoanPayment] =
    Db.connect(xa)(
      sql"INSERT INTO portfolio.loan_payments ($PaymentCols) VALUES ($p) RETURNING $PaymentCols".returning[LoanPayment].run().head
    )

  /** The payments of all of `owner`'s loans, oldest first. */
  def payments(owner: UserId): UIO[List[LoanPayment]] =
    Db.connect(xa)(
      sql"""SELECT p.id, p.liability_id, p.payment_date, p.principal, p.interest, p.fees, p.created_at FROM portfolio.loan_payments p
            JOIN portfolio.liabilities l ON l.id = p.liability_id WHERE l.owner_id = $owner ORDER BY p.payment_date, p.created_at"""
        .query[LoanPayment].run().toList
    )

  def deletePayment(owner: UserId, liability: LiabilityId, id: LoanPaymentId): UIO[Boolean] =
    Db.connect(xa)(
      sql"""DELETE FROM portfolio.loan_payments p USING portfolio.liabilities l
            WHERE p.id = $id AND p.liability_id = $liability AND l.id = p.liability_id AND l.owner_id = $owner""".update.run() > 0
    )
}

object BalanceSheet {
  val layer: URLayer[TransactorZIO, BalanceSheet] = ZLayer.derive[BalanceSheet]
}
