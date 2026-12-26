package moneystack.db

import moneystack.domain.*
import moneystack.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Analysts' trade recommendations. */
final class Recommendations(xa: TransactorZIO) {

  import Recommendations.Cols

  def publish(r: Recommendation): UIO[Recommendation] =
    Db.connect(xa)(sql"INSERT INTO recommendations ($Cols) VALUES ($r) RETURNING $Cols".returning[Recommendation].run().head)

  def listLatest(limit: Int): UIO[List[Recommendation]] =
    Db.connect(xa)(sql"SELECT $Cols FROM recommendations ORDER BY published_at DESC LIMIT $limit".query[Recommendation].run().toList)
}

object Recommendations {

  private val Cols = SqlLiteral(
    "id, model_portfolio_id, ticker, exchange, action, rationale, target_weight_bps, published_at, published_by"
  )

  val layer: URLayer[TransactorZIO, Recommendations] = ZLayer.derive[Recommendations]
}
