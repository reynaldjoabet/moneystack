package moneystack.service

import moneystack.api.InvestorApi
import moneystack.api.InvestorApi.{ModelError, Valuation}
import moneystack.db.{Holdings, Portfolios}
import moneystack.domain.*
import moneystack.external.MarketData

import zio.*

import java.time.LocalDate

/** Investors' portfolio valuations and performance, and analysts' model portfolios. */
final class PortfolioService(portfolios: Portfolios, holdings: Holdings, market: MarketData) {

  /** Each holding at its current quote; one without a quote is worth 0. */
  def value(p: Portfolio): UIO[Valuation] =
    for {
      hs  <- holdings.listFor(p.id)
      qts <- market.quotes(hs.map(h => (h.ticker, h.exchange)))
      now <- Clock.instant
    } yield InvestorApi.valuation(p, hs, qts, now)

  def performance(p: Portfolio, asOf: LocalDate): UIO[PortfolioPerformance] = value(p).map(InvestorApi.performance(_, asOf))

  /**
   * Saves the model when its allocations name each instrument once and add up to 100%. The allocations belong to this
   * new model, whatever model id the caller put in them (it can't know the new id yet).
   */
  def saveModel(mp: ModelPortfolio, alloc: List[ModelAllocation]): IO[ModelError, ModelPortfolio] =
    ZIO.fromEither(InvestorApi.checkModel(alloc)) *> portfolios.createModel(mp, alloc.map(_.copy(modelPortfolioId = mp.id)))
}

object PortfolioService {

  val layer: URLayer[Portfolios & Holdings & MarketData, PortfolioService] = ZLayer.derive[PortfolioService]
}
