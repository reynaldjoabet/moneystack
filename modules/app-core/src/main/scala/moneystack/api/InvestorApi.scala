package moneystack.api

import moneystack.domain.*

import java.time.{Instant, LocalDate}

/** Investor portfolios and analysts' model portfolios: what both apps' `PortfolioService` answer, and the rules. */
object InvestorApi {

  enum ModelError {
    case AllocationsNotFullyWeighted(totalBps: Int)
    case DuplicateInstrument(ticker: Ticker, exchange: Exchange)
  }

  final case class Valuation(
      portfolioId: PortfolioId,
      asOf: Instant,
      lines: List[ValuationLine],
      totalMarketValueMinor: AmountMinor,
      totalCostBasisMinor: AmountMinor,
      unrealizedPnLMinor: AmountMinor
  )

  final case class ValuationLine(
      ticker: Ticker,
      exchange: Exchange,
      quantity: Quantity,
      avgCostUnit: UnitPrice,
      marketPrice: Option[UnitPrice],
      marketValueMinor: AmountMinor,
      costBasisMinor: AmountMinor,
      unrealizedPnLMinor: AmountMinor
  )

  /** Values each holding at its quote; a holding without one is worth 0. */
  def valuation(p: Portfolio, holdings: List[Holding], quotes: List[Quote], now: Instant): Valuation = {
    val index = quotes.map(q => (q.ticker, q.exchange) -> q).toMap
    val lines = holdings.map { h =>
      val quote = index.get((h.ticker, h.exchange))
      val mvBd  = quote.fold(BigDecimal(0))(_.price.value * h.quantity.value)
      val cbBd  = h.avgCostUnit.value * h.quantity.value
      ValuationLine(
        ticker = h.ticker,
        exchange = h.exchange,
        quantity = h.quantity,
        avgCostUnit = h.avgCostUnit,
        marketPrice = quote.map(_.price),
        marketValueMinor = AmountMinor.assume((mvBd * 100).toLong),
        costBasisMinor = AmountMinor.assume((cbBd * 100).toLong),
        unrealizedPnLMinor = AmountMinor.assume(((mvBd - cbBd) * 100).toLong)
      )
    }
    Valuation(
      portfolioId = p.id,
      asOf = now,
      lines = lines,
      totalMarketValueMinor = AmountMinor.assume(lines.map(_.marketValueMinor.value).sum),
      totalCostBasisMinor = AmountMinor.assume(lines.map(_.costBasisMinor.value).sum),
      unrealizedPnLMinor = AmountMinor.assume(lines.map(_.unrealizedPnLMinor.value).sum)
    )
  }

  /**
   * Simple TWR proxy: unrealized P&L over cost basis. A production implementation needs cashflow-aware daily NAV and a
   * Modified Dietz or true TWR calculation against a benchmark.
   */
  def performance(v: Valuation, asOf: LocalDate): PortfolioPerformance = {
    val cost = v.totalCostBasisMinor.value.toDouble
    val pnl  = v.unrealizedPnLMinor.value.toDouble
    val twr  = if (cost == 0) 0 else math.round(pnl / cost * 10_000).toInt
    PortfolioPerformance(
      portfolioId = v.portfolioId,
      asOf = asOf,
      marketValueMinor = v.totalMarketValueMinor,
      costBasisMinor = v.totalCostBasisMinor,
      unrealizedPnLMinor = v.unrealizedPnLMinor,
      twrBpsToDate = Bps.assume(twr.max(0).min(100_000))
    )
  }

  /** A model's allocations name each instrument once and add up to 100% (10 000 bps). */
  def checkModel(alloc: List[ModelAllocation]): Either[ModelError, Unit] = {
    val total = alloc.map(_.weightBps.value).sum
    alloc.groupBy(a => (a.ticker, a.exchange)).collectFirst {
      case ((t, e), rows) if rows.size > 1 => ModelError.DuplicateInstrument(t, e)
    } match {
      case Some(dup)               => Left(dup)
      case None if total != 10_000 => Left(ModelError.AllocationsNotFullyWeighted(total))
      case None                    => Right(())
    }
  }
}
