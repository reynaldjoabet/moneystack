package moneystack.db

import moneystack.domain.*
import moneystack.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Positions in investors' portfolios, one per instrument. */
final class Holdings(xa: TransactorZIO) {

  import Holdings.Cols

  /** Adds the position, or replaces the one the portfolio already has in the same instrument. */
  def upsert(h: Holding): UIO[Holding] =
    Db.connect(xa)(
      sql"""INSERT INTO holdings ($Cols) VALUES ($h)
            ON CONFLICT (portfolio_id, ticker, exchange) DO UPDATE
              SET quantity = EXCLUDED.quantity, avg_cost_unit = EXCLUDED.avg_cost_unit, updated_at = EXCLUDED.updated_at
            RETURNING $Cols""".returning[Holding].run().head
    )

  def listFor(pid: PortfolioId): UIO[List[Holding]] =
    Db.connect(xa)(sql"SELECT $Cols FROM holdings WHERE portfolio_id = $pid ORDER BY ticker, exchange".query[Holding].run().toList)
}

object Holdings {

  private val Cols = SqlLiteral("id, portfolio_id, ticker, exchange, quantity, avg_cost_unit, updated_at")

  val layer: URLayer[TransactorZIO, Holdings] = ZLayer.derive[Holdings]
}
