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
    val parsedActivityCsv = CsvImport.parse(csv)
    assertEquals(parsedActivityCsv.errors, Nil)
    assertEquals(parsedActivityCsv.rows.map(_.kind), List(ActivityType.Buy, ActivityType.Deposit))
    assertEquals(parsedActivityCsv.rows.head.unitPrice, Some(BigDecimal("150.5")))
    assertEquals(parsedActivityCsv.rows.head.note.map(n => n: String), Some("first, lot"))
    assertEquals(parsedActivityCsv.rows(1).currency, CurrencyCode.USD)
  }

  test("reports every bad line and missing columns") {
    assertEquals(
      CsvImport.parse("date,type\n2026-01-01,buy").errors,
      List("missing columns: currency")
    )
    val parsedActivityCsv =
      CsvImport.parse("date,type,currency,quantity\n2026-13-01,buy,USD,1\n2026-01-01,teleport,USD,1\n2026-01-01,buy,USD,ten")
    assertEquals(parsedActivityCsv.errors.size, 3)
    assert(parsedActivityCsv.errors.head.startsWith("line 2"))
  }

  test("import keys are stable per account and ignore number formatting") {
    val firstActivityCsvRow =
      CsvImport.parse("date,type,currency,amount\n2026-01-01,deposit,USD,100.00").rows.head
    val secondActivityCsvRow =
      CsvImport.parse("date,type,currency,amount\n2026-01-01,deposit,USD,100").rows.head
    val account = InvestmentAccountId.assume(UUID.randomUUID())
    assertEquals(firstActivityCsvRow.key(account), secondActivityCsvRow.key(account))
    assertNotEquals(
      firstActivityCsvRow.key(account),
      firstActivityCsvRow.key(InvestmentAccountId.assume(UUID.randomUUID()))
    )
  }

  test("a key never changes, because stored ones have to be found again") {
    val activityCsvRow =
      CsvImport.parse("date,type,currency,amount\n2026-01-01,deposit,USD,100.00").rows.head
    // echo -n '00000000-0000-0001-0000-000000000001|2026-01-01|deposit||||100|0|USD' | shasum -a 256
    assertEquals(
      activityCsvRow.key(InvestmentAccountId.assume(UUID(1L, 1L))),
      "3a958054dd7472289945d4de2a7fabd43652facf9d1305f7bdac050712f94d2b"
    )
  }

  test("splits CSV with doubled quotes") {
    assertEquals(CsvImport.splitLine("a,\"b \"\"q\"\" c\",d"), List("a", "b \"q\" c", "d"))
  }

}
