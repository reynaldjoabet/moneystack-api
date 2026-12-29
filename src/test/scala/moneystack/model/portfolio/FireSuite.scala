package moneystack.model.portfolio

class FireSuite extends munit.FunSuite {

  private val fire = FireInput(
    BigDecimal(500_000),
    BigDecimal(40_000),
    BigDecimal(100_000),
    BigDecimal("0.025"),
    BigDecimal(0),
    BigDecimal("0.025"),
    BigDecimal("0.04"),
    40,
    None,
    90,
    200,
    7L
  )

  test(
    "FIRE: the FI number is expenses over the withdrawal rate; zero real return makes it arithmetic"
  ) {
    val fireResult = Fire.run(fire.copy(horizonAge = 69))
    assertEquals(fireResult.fireNumber, BigDecimal("1000000.00"))
    assertEquals(fireResult.yearsToFi, Some(5))
    assertEquals(fireResult.fiAge, Some(45))
    assertEquals(fireResult.retireAt, 45)
    // zero volatility: every simulation matches the deterministic path; 24 years of 40k from 1M leaves 40k
    assertEquals(fireResult.successRate, BigDecimal(1).setScale(4))
    assert(fireResult.projection.find(_.age == 45).exists(_.withdrawal == BigDecimal("40000.00")))
  }

  test("FIRE: volatility spreads outcomes and the seed makes them repeatable") {
    val noisy =
      fire.copy(expectedReturn = BigDecimal("0.07"), returnVolatility = BigDecimal("0.18"))
    val firstFireResult = Fire.run(noisy); val secondFireResult = Fire.run(noisy)
    assertEquals(firstFireResult.successRate, secondFireResult.successRate)
    val lastFirePercentiles = firstFireResult.percentiles.last
    assert(
      lastFirePercentiles.p10 <= lastFirePercentiles.p50 && lastFirePercentiles.p50 <= lastFirePercentiles.p90
    )
    assert(Fire.validate(fire.copy(withdrawalRate = BigDecimal(0))).isLeft)
  }

}
