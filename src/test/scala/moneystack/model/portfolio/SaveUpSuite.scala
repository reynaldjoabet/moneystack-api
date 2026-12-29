package moneystack.model.portfolio

import java.time.{LocalDate, YearMonth}

class SaveUpSuite extends munit.FunSuite {

  private val asOf = LocalDate.of(2026, 1, 15)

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

}
