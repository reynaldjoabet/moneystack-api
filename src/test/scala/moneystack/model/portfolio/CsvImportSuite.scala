package moneystack.model.portfolio

import java.util.UUID

import moneystack.model.money.CurrencyCode

class CsvImportSuite extends munit.FunSuite {

  test("parses quoted cells, optional columns and any column order") {
    val csv =
      """Type,Date,Symbol,Quantity,Price,Fee,Currency,Note
        |buy,2026-01-02,AAPL,10,150.5,1,USD,"first, lot"
        |deposit,2026-01-01,,,,0,usd,
        |""".stripMargin
    val parsed = CsvImport.parse(csv)
    assertEquals(parsed.errors, Nil)
    assertEquals(parsed.rows.map(_.kind), List(ActivityType.Buy, ActivityType.Deposit))
    assertEquals(parsed.rows.head.unitPrice, Some(BigDecimal("150.5")))
    assertEquals(parsed.rows.head.note.map(n => n: String), Some("first, lot"))
    assertEquals(parsed.rows(1).currency, CurrencyCode.USD)
  }

  test("reports every bad line and missing columns") {
    assertEquals(
      CsvImport.parse("date,type\n2026-01-01,buy").errors,
      List("missing columns: currency")
    )
    val parsed =
      CsvImport.parse("date,type,currency,quantity\n2026-13-01,buy,USD,1\n2026-01-01,teleport,USD,1\n2026-01-01,buy,USD,ten")
    assertEquals(parsed.errors.size, 3)
    assert(parsed.errors.head.startsWith("line 2"))
  }

  test("import keys are stable per account and ignore number formatting") {
    val firstImportRow =
      CsvImport.parse("date,type,currency,amount\n2026-01-01,deposit,USD,100.00").rows.head
    val secondImportRow =
      CsvImport.parse("date,type,currency,amount\n2026-01-01,deposit,USD,100").rows.head
    val account = InvestmentAccountId.assume(UUID.randomUUID())
    assertEquals(firstImportRow.key(account), secondImportRow.key(account))
    assertNotEquals(
      firstImportRow.key(account),
      firstImportRow.key(InvestmentAccountId.assume(UUID.randomUUID()))
    )
  }

  test("splits CSV with doubled quotes") {
    assertEquals(CsvImport.split("a,\"b \"\"q\"\" c\",d"), List("a", "b \"q\" c", "d"))
  }

}
