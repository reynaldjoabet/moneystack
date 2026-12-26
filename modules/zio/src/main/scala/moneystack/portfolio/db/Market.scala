package moneystack.portfolio.db

import moneystack.domain.UserId
import moneystack.portfolio.domain.*
import moneystack.portfolio.db.Codecs.given
import moneystack.platform.Db

import com.augustnagro.magnum.*
import com.augustnagro.magnum.magzio.TransactorZIO
import zio.*

import java.time.{Instant, LocalDate}

/** The shared instrument catalogue with classifications, quotes and FX rates. */
final class Market(xa: TransactorZIO) {

  private val AssetCols = SqlLiteral("id, symbol, name, kind, currency, created_at")

  /** `None` when the symbol is taken, also by a request at the same moment (the unique key decides). */
  def createAsset(a: Asset): UIO[Option[Asset]] =
    Db.connect(xa)(
      sql"""INSERT INTO portfolio.assets ($AssetCols) VALUES ($a) ON CONFLICT (symbol) DO NOTHING
            RETURNING $AssetCols""".returning[Asset].run().headOption
    )

  def assets: UIO[List[Asset]] =
    Db.connect(xa)(sql"SELECT $AssetCols FROM portfolio.assets ORDER BY symbol".query[Asset].run().toList)

  def assetBySymbol(s: Symbol): UIO[Option[Asset]] =
    Db.connect(xa)(sql"SELECT $AssetCols FROM portfolio.assets WHERE symbol = $s".query[Asset].run().headOption)

  /** Replaces an asset's categories under one taxonomy. */
  def classify(asset: AssetId, taxonomy: Taxonomy, cs: List[Classification]): UIO[Unit] =
    Db.transact(xa) {
      val _ = sql"DELETE FROM portfolio.classifications WHERE asset_id = $asset AND taxonomy = $taxonomy".update.run()
      val _ = batchUpdate(cs)(c =>
        sql"INSERT INTO portfolio.classifications (asset_id, taxonomy, category, weight_bps) VALUES ($c)".update
      )
    }

  def classifications: UIO[List[Classification]] =
    Db.connect(xa)(
      sql"SELECT asset_id, taxonomy, category, weight_bps FROM portfolio.classifications ORDER BY asset_id, taxonomy, category"
        .query[Classification].run().toList
    )

  def upsertQuotes(qs: List[Quote]): UIO[Unit] =
    Db.transact(xa) {
      val _ = batchUpdate(qs)(q =>
        sql"""INSERT INTO portfolio.quotes (asset_id, quote_date, close) VALUES ($q)
              ON CONFLICT (asset_id, quote_date) DO UPDATE SET close = EXCLUDED.close""".update
      )
    }

  def quotes(assets: List[AssetId]): UIO[List[Quote]] =
    if (assets.isEmpty) ZIO.succeed(Nil)
    else
      Db.connect(xa)(
        sql"SELECT asset_id, quote_date, close FROM portfolio.quotes WHERE asset_id = ANY($assets) ORDER BY asset_id, quote_date"
          .query[Quote].run().toList
      )

  /** Each asset's latest quote on or before `date`. */
  def latestQuotes(assets: List[AssetId], date: LocalDate): UIO[List[Quote]] =
    if (assets.isEmpty) ZIO.succeed(Nil)
    else
      Db.connect(xa)(
        sql"""SELECT q.asset_id, q.quote_date, q.close FROM portfolio.assets a
              CROSS JOIN LATERAL (
                SELECT asset_id, quote_date, close FROM portfolio.quotes
                WHERE asset_id = a.id AND quote_date <= $date ORDER BY quote_date DESC LIMIT 1
              ) q
              WHERE a.id = ANY($assets)""".query[Quote].run().toList
      )

  /** Each asset's latest `n` quotes on or before `date`. */
  def recentQuotes(assets: List[AssetId], date: LocalDate, n: Int): UIO[List[Quote]] =
    if (assets.isEmpty) ZIO.succeed(Nil)
    else
      Db.connect(xa)(
        sql"""SELECT q.asset_id, q.quote_date, q.close FROM portfolio.assets a
              CROSS JOIN LATERAL (
                SELECT asset_id, quote_date, close FROM portfolio.quotes
                WHERE asset_id = a.id AND quote_date <= $date ORDER BY quote_date DESC LIMIT $n
              ) q
              WHERE a.id = ANY($assets)""".query[Quote].run().toList
      )

  /** The assets `owner` follows, by symbol, and since when. */
  def watchlist(owner: UserId): UIO[List[(Asset, Instant)]] =
    Db.connect(xa)(
      sql"""SELECT a.id, a.symbol, a.name, a.kind, a.currency, a.created_at, w.added_at FROM portfolio.watchlist w
            JOIN portfolio.assets a ON a.id = w.asset_id WHERE w.owner_id = $owner ORDER BY a.symbol""".query[(Asset, Instant)].run().toList
    )

  /** False if there is no such asset; watching one twice changes nothing. */
  def watch(owner: UserId, asset: AssetId, at: Instant): UIO[Boolean] =
    Db.transact(xa) {
      val exists = sql"SELECT id FROM portfolio.assets WHERE id = $asset FOR KEY SHARE".query[AssetId].run().nonEmpty
      if (exists) {
        val _ = sql"""INSERT INTO portfolio.watchlist (owner_id, asset_id, added_at) VALUES ($owner, $asset, $at)
                      ON CONFLICT DO NOTHING""".update.run()
      }
      exists
    }

  def unwatch(owner: UserId, asset: AssetId): UIO[Boolean] =
    Db.connect(xa)(sql"DELETE FROM portfolio.watchlist WHERE owner_id = $owner AND asset_id = $asset".update.run() > 0)

  def upsertFx(rs: List[FxRate]): UIO[Unit] =
    Db.transact(xa) {
      val _ = batchUpdate(rs)(r =>
        sql"""INSERT INTO portfolio.fx_rates (from_ccy, to_ccy, rate_date, rate) VALUES ($r)
              ON CONFLICT (from_ccy, to_ccy, rate_date) DO UPDATE SET rate = EXCLUDED.rate""".update
      )
    }

  def fxRates: UIO[List[FxRate]] =
    Db.connect(xa)(sql"SELECT from_ccy, to_ccy, rate_date, rate FROM portfolio.fx_rates ORDER BY rate_date".query[FxRate].run().toList)
}

object Market {
  val layer: URLayer[TransactorZIO, Market] = ZLayer.derive[Market]
}
