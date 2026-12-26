package moneystack.api

import moneystack.api.InvestorApi.ModelError
import moneystack.domain.*

import java.time.{Instant, LocalDate}
import java.util.UUID

class InvestorApiSpec extends munit.FunSuite {

  // Quantity and UnitPrice have no rule (Pure), and iron can't decode BigDecimal("…") while compiling: hence assume.
  private val now   = Instant.parse("2026-12-01T10:00:00Z")
  private val model = ModelPortfolioId(UUID.randomUUID())

  private def alloc(ticker: Ticker, bps: WeightBps, exchange: Exchange = Exchange("NYSE")): ModelAllocation =
    ModelAllocation(model, ticker, exchange, bps)

  test("a model adds up to exactly 100%") {
    assertEquals(InvestorApi.checkModel(List(alloc(Ticker("VTI"), WeightBps(6000)), alloc(Ticker("BND"), WeightBps(4000)))), Right(()))
  }

  test("refused: a model under or over 100%, with the total it has") {
    assertEquals(
      InvestorApi.checkModel(List(alloc(Ticker("VTI"), WeightBps(6000)), alloc(Ticker("BND"), WeightBps(3000)))),
      Left(ModelError.AllocationsNotFullyWeighted(9000))
    )
    assertEquals(
      InvestorApi.checkModel(List(alloc(Ticker("VTI"), WeightBps(6000)), alloc(Ticker("BND"), WeightBps(5000)))),
      Left(ModelError.AllocationsNotFullyWeighted(11000))
    )
    assertEquals(InvestorApi.checkModel(Nil), Left(ModelError.AllocationsNotFullyWeighted(0)))
  }

  test("refused: the same instrument twice, even when the weights add up") {
    assertEquals(
      InvestorApi.checkModel(List(alloc(Ticker("VTI"), WeightBps(5000)), alloc(Ticker("VTI"), WeightBps(5000)))),
      Left(ModelError.DuplicateInstrument(Ticker("VTI"), Exchange("NYSE")))
    )
  }

  test("the same ticker on two exchanges is two instruments") {
    assertEquals(
      InvestorApi.checkModel(List(alloc(Ticker("SHEL"), WeightBps(5000)), alloc(Ticker("SHEL"), WeightBps(5000), Exchange("LSE")))),
      Right(())
    )
  }

  test("valuation: each holding at its quote, one without a quote worth 0, totals in minor units") {
    val portfolio = Portfolio(PortfolioId(UUID.randomUUID()), UserId(UUID.randomUUID()), Title("Long term"), CurrencyCode("USD"), None, now)
    def holding(ticker: Ticker, qty: String, cost: String) =
      Holding(
        HoldingId(UUID.randomUUID()),
        portfolio.id,
        ticker,
        Exchange("NASDAQ"),
        Quantity.assume(BigDecimal(qty)),
        UnitPrice.assume(BigDecimal(cost)),
        now
      )
    val quotes = List(Quote(Ticker("AAPL"), Exchange("NASDAQ"), UnitPrice.assume(BigDecimal("180.25")), CurrencyCode("USD"), now, "test"))

    val v =
      InvestorApi.valuation(portfolio, List(holding(Ticker("AAPL"), "10", "150"), holding(Ticker("MSFT"), "2", "300.50")), quotes, now)

    assertEquals(v.lines.map(_.marketValueMinor.value), List(180_250L, 0L))
    assertEquals(v.lines.map(_.costBasisMinor.value), List(150_000L, 60_100L))
    assertEquals(v.lines.map(_.marketPrice.map(_.value)), List(Some(BigDecimal("180.25")), None))
    assertEquals(v.totalMarketValueMinor.value, 180_250L)
    assertEquals(v.totalCostBasisMinor.value, 210_100L)
    assertEquals(v.unrealizedPnLMinor.value, -29_850L)

    // A loss reads as 0 bps: Bps can't be negative.
    assertEquals(InvestorApi.performance(v, LocalDate.of(2026, 12, 1)).twrBpsToDate.value, 0)
  }

  test("performance: unrealized gain over cost basis, in bps") {
    val portfolio = Portfolio(PortfolioId(UUID.randomUUID()), UserId(UUID.randomUUID()), Title("Gain"), CurrencyCode("USD"), None, now)
    val h         = Holding(
      HoldingId(UUID.randomUUID()),
      portfolio.id,
      Ticker("AAPL"),
      Exchange("NASDAQ"),
      Quantity.assume(BigDecimal(10)),
      UnitPrice.assume(BigDecimal(100)),
      now
    )
    val q = Quote(Ticker("AAPL"), Exchange("NASDAQ"), UnitPrice.assume(BigDecimal(125)), CurrencyCode("USD"), now, "test")
    val v = InvestorApi.valuation(portfolio, List(h), List(q), now)
    assertEquals(InvestorApi.performance(v, LocalDate.of(2026, 12, 1)).twrBpsToDate.value, 2500)
  }
}
