package moneystack.model.portfolio

import java.time.LocalDate

class DepreciationSuite extends munit.FunSuite {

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
