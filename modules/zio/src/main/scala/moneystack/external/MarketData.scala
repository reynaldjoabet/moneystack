package moneystack.external

import moneystack.domain.*

import zio.*

/** Market-data provider. Iron types on [[Quote]] mean upstream payloads are checked at the boundary. */
trait MarketData {
  def quote(ticker: Ticker, exchange: Exchange): UIO[Option[Quote]]
  def quotes(refs: List[(Ticker, Exchange)]): UIO[List[Quote]]
}

/** A fixed snapshot, for development and tests, as the cats app's `SandboxMarketData`. */
final class SandboxMarketData(snapshot: Map[(Ticker, Exchange), Quote]) extends MarketData {
  def quote(ticker: Ticker, exchange: Exchange): UIO[Option[Quote]] = ZIO.succeed(snapshot.get((ticker, exchange)))
  def quotes(refs: List[(Ticker, Exchange)]): UIO[List[Quote]]      = ZIO.succeed(refs.flatMap(snapshot.get))
}

object SandboxMarketData {

  /** No quotes at all, as the cats app starts with. */
  val layer: ULayer[MarketData] = ZLayer.succeed(SandboxMarketData(Map.empty))
}
