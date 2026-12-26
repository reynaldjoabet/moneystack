package moneystack.service

import moneystack.domain.*
import moneystack.api.InvestorApi
import moneystack.db.{Holdings, Portfolios}
import moneystack.external.MarketData

import cats.effect.*
import cats.syntax.all.*

import java.time.{Instant, LocalDate}

/**
 * Portfolio-level operations: build the live valuation, derive performance
 * metrics, validate allocations sum to 100%.
 */
trait PortfolioService[F[_]] {

  def value(p: Portfolio): F[PortfolioService.Valuation]
  def performance(p: Portfolio, asOf: LocalDate): F[PortfolioPerformance]
  def saveModel(mp: ModelPortfolio, alloc: List[ModelAllocation]): F[Either[PortfolioService.Error, ModelPortfolio]]
}

object PortfolioService {

  export moneystack.api.InvestorApi.{Valuation, ValuationLine}

  type Error = moneystack.api.InvestorApi.ModelError
  val Error = moneystack.api.InvestorApi.ModelError

  def make[F[_]: Async](
      portfolios: Portfolios[F],
      holdings: Holdings[F],
      marketData: MarketData[F]
  ): PortfolioService[F] = new PortfolioService[F] {

    def value(p: Portfolio): F[Valuation] =
      for {
        hs  <- holdings.listFor(p.id)
        qts <- marketData.quotes(hs.map(h => (h.ticker, h.exchange)))
        now <- Async[F].delay(Instant.now())
      } yield InvestorApi.valuation(p, hs, qts, now)

    def performance(p: Portfolio, asOf: LocalDate): F[PortfolioPerformance] =
      value(p).map(InvestorApi.performance(_, asOf))

    def saveModel(mp: ModelPortfolio, alloc: List[ModelAllocation]): F[Either[Error, ModelPortfolio]] =
      // The allocations belong to this new model, whatever model id the caller put in them.
      InvestorApi.checkModel(alloc).traverse(_ => portfolios.createModel(mp, alloc.map(_.copy(modelPortfolioId = mp.id))))
  }
}
