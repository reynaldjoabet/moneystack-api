package moneystack.model.portfolio

import java.time.{Instant, LocalDate, YearMonth}
import java.util.UUID

import moneystack.model.money.CurrencyCode
import moneystack.model.text.Title
import resourceserver.model.jose.Subject

class PlanningSuite extends munit.FunSuite {

  private val asOf = LocalDate.of(2026, 1, 15)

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

  test("save-up at zero return needs exactly the remaining amount per month") {
    val saveUpInput = SaveUpInput(
      BigDecimal(0),
      BigDecimal(1200),
      Some(LocalDate.of(2027, 1, 15)),
      BigDecimal(100),
      BigDecimal(0)
    )
    val overview = SaveUp.overview(saveUpInput, asOf)
    assertEquals(overview.health, "on_track")
    assertEquals(overview.projectedAtTargetDate, Some(BigDecimal("1200.00")))
    assertEquals(overview.requiredMonthlyContribution, Some(BigDecimal("100.00")))
    assertEquals(overview.projectedCompletion.map(YearMonth.from), Some(YearMonth.of(2026, 12)))
    assertEquals(overview.trajectory.size, 12)
  }

  test("save-up health: at risk within 90% of target, off track below") {
    def health(monthly: Int) =
      SaveUp
        .overview(
          SaveUpInput(
            BigDecimal(0),
            BigDecimal(1000),
            Some(LocalDate.of(2026, 11, 15)),
            BigDecimal(monthly),
            BigDecimal(0)
          ),
          asOf
        )
        .health
    assertEquals(health(100), "on_track")
    assertEquals(health(92), "at_risk")
    assertEquals(health(50), "off_track")
  }

  test("save-up scenarios bracket the nominal path") {
    val overview = SaveUp.overview(
      SaveUpInput(
        BigDecimal(10000),
        BigDecimal(50000),
        Some(LocalDate.of(2031, 1, 1)),
        BigDecimal(300),
        BigDecimal("0.06")
      ),
      asOf
    )
    val lastSaveUpPoint = overview.trajectory.last
    assert(
      lastSaveUpPoint.pessimistic < lastSaveUpPoint.nominal && lastSaveUpPoint.nominal < lastSaveUpPoint.optimistic
    )
    assert(overview.projectedAtTargetDate.get > BigDecimal(10000 + 300 * 59))
  }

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

  private def loan(rate: String, months: Int, extra: Int = 0) =
    Liability(
      LiabilityId.assume(UUID.randomUUID()),
      Subject.assume(UUID.randomUUID().toString),
      LiabilityKind.Mortgage,
      Title("Home"),
      CurrencyCode.USD,
      BigDecimal(100_000),
      BigDecimal(rate),
      months,
      LocalDate.of(2026, 1, 1),
      BigDecimal(extra),
      None,
      true,
      Instant.EPOCH
    )

  test("annuity payment and a schedule that pays off on time") {
    val mortgage = loan("0.06", 360)
    assertEquals(
      Amortization.monthlyPayment(mortgage.principal, mortgage.annualRate, 360),
      BigDecimal("599.55")
    )
    val loanInstallments = Amortization.forLiability(mortgage)
    assert(
      loanInstallments.size <= 361 && loanInstallments.size >= 359,
      loanInstallments.size.toString
    )
    assertEquals(loanInstallments.last.balance, BigDecimal("0.00"))
    assertEquals(
      Amortization.monthlyPayment(BigDecimal(1200), BigDecimal(0), 12),
      BigDecimal("100.00")
    )
  }

  test("extra payments shorten the loan; statements re-anchor the balance") {
    val mortgage = loan("0.06", 360, extra = 400)
    assert(Amortization.forLiability(mortgage).size < 200)
    val stated = List(LiabilityStatement(mortgage.id, LocalDate.of(2027, 1, 1), BigDecimal(50_000)))
    assertEquals(
      Amortization.balanceOn(mortgage, stated, LocalDate.of(2027, 1, 1)),
      BigDecimal("50000.00")
    )
    assert(Amortization.balanceOn(mortgage, stated, LocalDate.of(2027, 3, 1)) < BigDecimal(50_000))
    assertEquals(Amortization.balanceOn(mortgage, Nil, LocalDate.of(2025, 12, 1)), BigDecimal(0))
  }

  test("vehicle depreciation follows the class curve, scaled by pace") {
    val bought = LocalDate.of(2024, 1, 1)
    assertEquals(
      Depreciation
        .value(BigDecimal(20_000), bought, VehicleClass.Sedan, DepreciationPace.Average, bought),
      BigDecimal(20_000)
    )
    val oneYear = Depreciation.value(
      BigDecimal(20_000),
      bought,
      VehicleClass.Sedan,
      DepreciationPace.Average,
      bought.plusDays(366)
    )
    assert(math.abs(oneYear.toDouble - 16_000) < 20, oneYear.toString)
    val slow = Depreciation.value(
      BigDecimal(20_000),
      bought,
      VehicleClass.Sedan,
      DepreciationPace.Slow,
      bought.plusDays(366)
    )
    assert(slow > oneYear)
  }

}
