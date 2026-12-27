package moneystack.model.money

class DecimalTextSuite extends munit.FunSuite {

  test("reads decimals from outside, but none that is expensive to round") {
    assertEquals(DecimalText.parse("-12.50"), Some(BigDecimal("-12.50")))
    assertEquals(DecimalText.parse("1E-7"), Some(BigDecimal("0.0000001")))
    List("1e1000000000", "1e-1000000000", "9" * 100, "", "NaN", "1,5").foreach(text =>
      assertEquals(DecimalText.parse(text), None, text)
    )
  }

}
