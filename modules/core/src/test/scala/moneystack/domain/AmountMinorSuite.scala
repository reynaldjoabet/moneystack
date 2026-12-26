package moneystack.domain

class AmountMinorSuite extends munit.FunSuite {

  private val max = AmountMinor(Long.MaxValue)
  private val min = AmountMinor(Long.MinValue)

  test("plus, minus and negate keep the sign") {
    assertEquals(AmountMinor(150L).plus(AmountMinor(-200L)), AmountMinor(-50L))
    assertEquals(AmountMinor(150L).minus(AmountMinor(200L)), AmountMinor(-50L))
    assertEquals(AmountMinor(150L).negate, AmountMinor(-150L))
    assertEquals(AmountMinor.Zero.negate, AmountMinor.Zero)
  }

  test("isZero, isPositive and isNegative") {
    val signs = List(-1L, 0L, 1L).map(AmountMinor.assume).map(a => (a.isNegative, a.isZero, a.isPositive))
    assertEquals(signs, List((true, false, false), (false, true, false), (false, false, true)))
  }

  test("total adds a collection; an empty one is zero") {
    assertEquals(List(AmountMinor(100L), AmountMinor(-30L), AmountMinor(5L)).total, AmountMinor(75L))
    assertEquals(List.empty[AmountMinor].total, AmountMinor.Zero)
  }

  test("refused: a result that doesn't fit, instead of wrapping around") {
    val _ = intercept[ArithmeticException](max.plus(AmountMinor(1L)))
    val _ = intercept[ArithmeticException](min.minus(AmountMinor(1L)))
    val _ = intercept[ArithmeticException](min.negate)
    val _ = intercept[ArithmeticException](List(max, AmountMinor(1L)).total)
  }

  test("bpsOf: a share in basis points, rounded half up; none of a zero base") {
    assertEquals(AmountMinor(25L).bpsOf(AmountMinor(100L)), Some(BigDecimal(2_500)))
    assertEquals(AmountMinor(-25L).bpsOf(AmountMinor(100L)), Some(BigDecimal(-2_500)))
    assertEquals(AmountMinor(1L).bpsOf(AmountMinor(20_000L)), Some(BigDecimal(1)))
    assertEquals(AmountMinor(1L).bpsOf(AmountMinor.Zero), None)
    assertEquals(max.bpsOf(AmountMinor(1L)), Some(BigDecimal(Long.MaxValue) * 10_000))
  }
}
