package moneystack.portfolio.domain

import moneystack.domain.*
import moneystack.portfolio.api.PortfolioApi

import java.time.{Instant, LocalDate}
import java.util.UUID

/** Fixed-principal loans, recorded payments, and the price change of watched assets. */
class LoanPaymentsSuite extends munit.FunSuite {

  private def d(m: Int, day: Int) = LocalDate.of(2026, m, day)

  private val loan = Liability(
    LiabilityId.assume(UUID.randomUUID()),
    UserId.assume(UUID.randomUUID()),
    LiabilityKind.Personal,
    Title("Loan"),
    CurrencyCode.USD,
    BigDecimal(12_000),
    BigDecimal("0.12"),
    12,
    d(1, 1),
    BigDecimal(0),
    None,
    active = true,
    Instant.EPOCH
  )

  private def payment(date: LocalDate, principal: Int, interest: Int = 0) =
    LoanPayment(
      LoanPaymentId.assume(UUID.randomUUID()),
      loan.id,
      date,
      BigDecimal(principal),
      BigDecimal(interest),
      BigDecimal(0),
      Instant.EPOCH
    )

  test("fixed principal: the same principal each month, less interest each time") {
    val rows = Amortization.forLiability(loan.copy(repayment = Repayment.FixedPrincipal))
    assertEquals(rows.size, 12)
    assertEquals(rows.map(_.principal).distinct, List(BigDecimal("1000.00")))
    assertEquals(rows.take(3).map(_.payment), List(BigDecimal("1120.00"), BigDecimal("1110.00"), BigDecimal("1100.00")))
    assertEquals(rows.last.balance, BigDecimal("0.00"))
    assertEquals(Amortization.monthlyPayment(loan.copy(repayment = Repayment.FixedPrincipal)), BigDecimal("1120.00"))
  }

  test("principal that doesn't divide evenly is still paid off within the term") {
    val rows = Amortization.forLiability(loan.copy(principal = BigDecimal(100), termMonths = 3, repayment = Repayment.FixedPrincipal))
    assertEquals(rows.map(_.principal), List(BigDecimal("33.34"), BigDecimal("33.34"), BigDecimal("33.32")))
  }

  test("recorded payments lower the balance by their principal only, instead of the schedule") {
    val ps = List(payment(d(2, 1), 500, 120), payment(d(3, 1), 700, 115))
    assertEquals(
      List(d(1, 15), d(2, 1), d(2, 28), d(3, 1), d(12, 1)).map(Amortization.balanceOn(loan, Nil, _, ps)),
      List("12000.00", "11500.00", "11500.00", "10800.00", "10800.00").map(BigDecimal(_))
    )
  }

  test("a statement resets the balance; payments up to its day are already in it") {
    val ps        = List(payment(d(2, 1), 500), payment(d(6, 1), 900))
    val statement = List(LiabilityStatement(loan.id, d(3, 1), BigDecimal(8_000)))
    assertEquals(Amortization.balanceOn(loan, statement, d(2, 15), ps), BigDecimal("11500.00"))
    assertEquals(Amortization.balanceOn(loan, statement, d(5, 1), ps), BigDecimal("8000.00"))
    assertEquals(Amortization.balanceOn(loan, statement, d(6, 1), ps), BigDecimal("7100.00"))
  }

  test("a payment is made against what was owed before it, not the projection for that day") {
    val statement = List(LiabilityStatement(loan.id, d(3, 1), BigDecimal(8_000)))
    assertEquals(Amortization.owedBefore(loan, Nil, d(2, 1), Nil), BigDecimal("12000.00"))
    assertEquals(Amortization.owedBefore(loan, Nil, d(3, 1), List(payment(d(2, 1), 500))), BigDecimal("11500.00"))
    assertEquals(Amortization.owedBefore(loan, statement, d(4, 1), List(payment(d(2, 1), 500))), BigDecimal("8000.00"))
  }

  private def split(amount: Int, principal: Option[Int] = None, interest: Option[Int] = None, fees: Option[Int] = None) =
    Amortization.split(
      loan,
      BigDecimal(12_000),
      BigDecimal(amount),
      principal.map(BigDecimal(_)),
      interest.map(BigDecimal(_)),
      fees.map(BigDecimal(_))
    )
      .map((p, i, f) => (p.toInt, i.toInt, f.toInt))

  test("the parts left out are worked out: a month's interest, then principal") {
    assertEquals(split(1_000), Some((880, 120, 0)))
    assertEquals(split(1_000, fees = Some(30)), Some((850, 120, 30)))
    assertEquals(split(1_000, principal = Some(900)), Some((900, 100, 0)))
    assertEquals(split(50), Some((0, 50, 0)), "less than the interest pays no principal")
  }

  test("refused: parts that don't add up, are negative, or pay more than is owed") {
    assertEquals(split(1_000, principal = Some(500), interest = Some(100)), None)
    assertEquals(split(100, principal = Some(200)), None)
    assertEquals(split(10, fees = Some(20)), None)
    assertEquals(split(0), None)
    assertEquals(split(13_000, interest = Some(0)), None)
  }

  test("a watched asset shows its latest price and the change since the quote before") {
    val a = Asset(AssetId.assume(UUID.randomUUID()), Symbol("ACME"), Title("Acme"), AssetKind.Equity, CurrencyCode.USD, Instant.EPOCH)
    def q(day: Int, c: Int) = Quote(a.id, d(1, day), BigDecimal(c))
    val w                   = PortfolioApi.watched(a, Instant.EPOCH, List(q(2, 100), q(5, 110)))
    assertEquals((w.price, w.priceDate, w.changePct), (Some(BigDecimal(110)), Some(d(1, 5)), Some(BigDecimal("10.00"))))
    assertEquals(PortfolioApi.watched(a, Instant.EPOCH, Nil).price, None)
  }
}
