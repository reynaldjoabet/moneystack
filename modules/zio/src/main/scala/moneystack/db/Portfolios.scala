package moneystack.db

import moneystack.domain.*
import moneystack.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

/** Model portfolios and investors' portfolios. The same tables and statements as the cats app's `Portfolios`. */
final class Portfolios(xa: TransactorZIO) {

  import Portfolios.*

  /** The model with its allocations, in one transaction and one batch. */
  def createModel(mp: ModelPortfolio, alloc: List[ModelAllocation]): UIO[ModelPortfolio] =
    Db.transact(xa) {
      val saved = sql"INSERT INTO model_portfolios ($ModelCols) VALUES ($mp) RETURNING $ModelCols".returning[ModelPortfolio].run().head
      val _     = batchUpdate(alloc)(a =>
        sql"""INSERT INTO model_allocations (model_portfolio_id, ticker, exchange, weight_bps) VALUES ($a)
              ON CONFLICT (model_portfolio_id, ticker, exchange) DO UPDATE SET weight_bps = EXCLUDED.weight_bps""".update
      )
      saved
    }

  /** The newest first; at most `limit`. */
  def listModels(limit: Int): UIO[List[ModelPortfolio]] =
    Db.connect(xa)(sql"SELECT $ModelCols FROM model_portfolios ORDER BY updated_at DESC LIMIT $limit".query[ModelPortfolio].run().toList)

  def modelAllocations(id: ModelPortfolioId): UIO[List[ModelAllocation]] =
    Db.connect(xa)(
      sql"""SELECT model_portfolio_id, ticker, exchange, weight_bps FROM model_allocations
            WHERE model_portfolio_id = $id ORDER BY weight_bps DESC, ticker, exchange""".query[ModelAllocation].run().toList
    )

  def createPortfolio(p: Portfolio): UIO[Portfolio] =
    Db.connect(xa)(sql"INSERT INTO portfolios ($PortfolioCols) VALUES ($p) RETURNING $PortfolioCols".returning[Portfolio].run().head)

  def listFor(userId: UserId): UIO[List[Portfolio]] =
    Db.connect(xa)(sql"SELECT $PortfolioCols FROM portfolios WHERE user_id = $userId ORDER BY created_at".query[Portfolio].run().toList)

  def find(id: PortfolioId): UIO[Option[Portfolio]] =
    Db.connect(xa)(sql"SELECT $PortfolioCols FROM portfolios WHERE id = $id".query[Portfolio].run().headOption)

  /** One page of the users whose portfolio follows `model`, after `after`, in id order, with their Telegram chat. */
  def followers(model: ModelPortfolioId, after: Option[UserId], limit: Int): UIO[List[(UserId, Option[TelegramChatId])]] = {
    val from: Frag = after.fold(sql"")(id => sql"AND u.id > $id")
    Db.connect(xa)(
      sql"""SELECT DISTINCT u.id, u.telegram_chat_id FROM portfolios p JOIN users u ON u.id = p.user_id
            WHERE p.backed_by = $model $from ORDER BY u.id LIMIT $limit""".query[(UserId, Option[TelegramChatId])].run().toList
    )
  }
}

object Portfolios {

  private val ModelCols     = SqlLiteral("id, name, strategy, created_by, created_at, updated_at, description")
  private val PortfolioCols = SqlLiteral("id, user_id, name, base_currency, backed_by, created_at")

  val layer: URLayer[TransactorZIO, Portfolios] = ZLayer.derive[Portfolios]
}
