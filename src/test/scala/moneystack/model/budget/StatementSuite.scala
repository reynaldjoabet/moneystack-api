package moneystack.model.budget

import java.time.LocalDate
import java.util.UUID

import moneystack.model.money.CurrencyCode

/**
  * Files of banks: what is read from them, and that nothing is guessed that could be wrong.
  */
final class StatementSuite extends munit.FunSuite {

  given CanEqual[LocalDate, LocalDate]             = CanEqual.derived
  given CanEqual[ParsedStatement, ParsedStatement] = CanEqual.derived

  private val usd = CurrencyCode.USD

  private def shown(parsedStatement: ParsedStatement) = parsedStatement.rows.map(row =>
    (
      row.date.toString,
      row.kind.key,
      row.amountMinor,
      row.title: String,
      row.note.map(n => n: String)
    )
  )

  // ---- OFX ----

  private val sgml =
    """OFXHEADER:100
      |DATA:OFXSGML
      |
      |<OFX><BANKMSGSRSV1><STMTTRNRS><STMTRS><CURDEF>USD
      |<BANKACCTFROM><ACCTID>123</BANKACCTFROM>
      |<BANKTRANLIST>
      |<STMTTRN>
      |<TRNTYPE>DEBIT
      |<DTPOSTED>20260105120000[-5:EST]
      |<TRNAMT>-12.50
      |<FITID>A1
      |<NAME>Bread &amp; Butter
      |<MEMO>Card 1234
      |</STMTTRN>
      |<STMTTRN>
      |<TRNTYPE>CREDIT
      |<DTPOSTED>20260106
      |<TRNAMT>+1000
      |<FITID>A2
      |<NAME>Salary
      |</STMTTRN>
      |</BANKTRANLIST></STMTRS></STMTTRNRS></BANKMSGSRSV1></OFX>""".stripMargin

  private def xml(transactions: String*) =
    s"""<?xml version="1.0"?><OFX><CCSTMTRS><CURDEF>USD</CURDEF>${transactions.mkString}</CCSTMTRS></OFX>"""

  private def transactionXml(fields: String) = s"<STMTTRN>$fields</STMTTRN>"

  test("OFX: the older form, without closing tags") {
    assertEquals(
      shown(OfxStatement.parse(sgml, usd)),
      List(
        ("2026-01-05", "expense", 1250L, "Bread & Butter", Some("Card 1234")),
        ("2026-01-06", "income", 100000L, "Salary", None)
      )
    )
  }

  test("OFX: XML, on one line and in any case, with a decimal comma") {
    val parsedStatement = OfxStatement.parse(
      xml(
        "<stmttrn><dtposted>20260105</dtposted><trnamt>-1,5</trnamt><memo>Only a memo</memo></stmttrn>"
      ),
      usd
    )
    assertEquals(
      shown(parsedStatement),
      List(("2026-01-05", "expense", 150L, "Only a memo", None))
    )
  }

  test("OFX: the bank's id is the key, so equal purchases stay two and the name may change") {
    def rows(name: String) = OfxStatement
      .parse(
        xml(
          List("1", "2").map(id =>
            transactionXml(
              s"<DTPOSTED>20260105</DTPOSTED><TRNAMT>-3</TRNAMT><FITID>$id</FITID><NAME>$name</NAME>"
            )
          )*
        ),
        usd
      )
      .rows
    val account = BudgetAccountId.assume(UUID.randomUUID())
    val other   = BudgetAccountId.assume(UUID.randomUUID())
    assertEquals(rows("Coffee").map(_.key(account)).distinct.size, 2)
    assertEquals(rows("Coffee").map(_.key(account)), rows("COFFEE LTD").map(_.key(account)))
    assertNotEquals(rows("Coffee").map(_.key(account)), rows("Coffee").map(_.key(other)))
  }

  test("OFX: refused, another currency, several accounts, and no statement") {
    val euros = CurrencyCode.EUR
    assertEquals(
      OfxStatement.parse(sgml, euros).errors,
      List("the statement isn't in the account's currency, EUR")
    )
    assertEquals(
      OfxStatement.parse(xml() + xml(), usd).errors,
      List("the file has several statements, import one account at a time")
    )
    assertEquals(
      OfxStatement.parse("date,title,amount", usd).errors,
      List("the file has no statement of an account")
    )
  }

  test("OFX: each wrong transaction is named, with what is wrong") {
    val parsedStatement = OfxStatement.parse(
      xml(
        transactionXml("<TRNAMT>1</TRNAMT><NAME>A</NAME>"),
        transactionXml("<DTPOSTED>20260230</DTPOSTED><TRNAMT>1</TRNAMT><NAME>A</NAME>"),
        transactionXml("<DTPOSTED>20260105</DTPOSTED><NAME>A</NAME>"),
        transactionXml("<DTPOSTED>20260105</DTPOSTED><TRNAMT>1.2.3</TRNAMT><NAME>A</NAME>"),
        transactionXml("<DTPOSTED>20260105</DTPOSTED><TRNAMT>0</TRNAMT><NAME>A</NAME>"),
        transactionXml("<DTPOSTED>20260105</DTPOSTED><TRNAMT>1</TRNAMT>")
      ),
      usd
    )
    assertEquals(
      parsedStatement.errors,
      List(
        "transaction 1: it has no date",
        "transaction 2: invalid date 20260230",
        "transaction 3: it has no amount",
        "transaction 4: the amount is not a number: 1.2.3",
        "transaction 5: the amount must not be zero",
        "transaction 6: it has no name"
      )
    )
  }

  test("OFX: an entity that somebody defines is only text") {
    val attack =
      """<!DOCTYPE x [<!ENTITY file SYSTEM "file:///etc/passwd">]>""" +
        xml(
          transactionXml("<DTPOSTED>20260105</DTPOSTED><TRNAMT>1</TRNAMT><NAME>&file;</NAME>")
        )
    assertEquals(OfxStatement.parse(attack, usd).rows.map(_.title: String), List("&file;"))
  }

  test("OFX: a file made to be slow is read in a moment") {
    val before = System.nanoTime()
    val opened = OfxStatement.parse(xml("<STMTTRN>" * 200_000), usd)
    val tags   = OfxStatement.parse(xml(transactionXml("<NAME>" * 200_000)), usd)
    assert(System.nanoTime() - before < 5_000_000_000L)
    assertEquals((opened.rows.size, tags.rows.size), (0, 0))
  }

  // ---- QIF ----

  private def qif(dates: String*) =
    dates.map(date => s"D$date\nT-5.00\nPShop\n^\n").mkString("!Type:Bank\n", "", "")

  private def dates(parsedStatement: ParsedStatement) = parsedStatement.rows.map(_.date.toString)

  test("QIF: the fields, without other sections, splits and the accounts of transfers") {
    val parsedStatement = QifStatement.parse(
      """!Type:Cat
        |NFood
        |^
        |!Type:Bank
        |D13/01/2026
        |T-1,234.56
        |PShop
        |MWeekly
        |LFood/Home
        |SFood
        |$-1000
        |^
        |D14/01/2026
        |T20
        |PFrom savings
        |L[Savings]
        |^""".stripMargin,
      None
    )
    assertEquals(parsedStatement.errors, Nil)
    assertEquals(
      shown(parsedStatement),
      List(
        ("2026-01-13", "expense", 123456L, "Shop", Some("Weekly")),
        ("2026-01-14", "income", 2000L, "From savings", None)
      )
    )
    assertEquals(parsedStatement.rows.map(_.category), List(Some("Food"), None))
  }

  test("QIF: the order of day and month comes from the dates, or from the one who imports") {
    assertEquals(
      dates(QifStatement.parse(qif("05/01/2026", "13/01/2026"), None)),
      List("2026-01-05", "2026-01-13")
    )
    assertEquals(
      dates(QifStatement.parse(qif("1/5'26", "1/13'26"), None)),
      List("2026-01-05", "2026-01-13")
    )
    assertEquals(dates(QifStatement.parse(qif("2026-01-05"), None)), List("2026-01-05"))
    val unclear = qif("05/01/2026", "06/01/2026")
    assertEquals(
      QifStatement.parse(unclear, None),
      ParsedStatement(
        Nil,
        List("the dates can be read in two ways, say which with dateOrder=dmy or dateOrder=mdy")
      )
    )
    assertEquals(
      dates(QifStatement.parse(unclear, Some(DateOrder.DayFirst))),
      List("2026-01-05", "2026-01-06")
    )
    assertEquals(
      dates(QifStatement.parse(unclear, Some(DateOrder.MonthFirst))),
      List("2026-05-01", "2026-06-01")
    )
    assertEquals(
      QifStatement.parse(qif("13/01/2026", "01/13/2026"), None).errors,
      List("the dates are written in different ways")
    )
  }

  test("QIF: years of two digits, and dates that aren't there") {
    assertEquals(
      dates(QifStatement.parse(qif("13/1/69", "13/1/70"), None)),
      List("2069-01-13", "1970-01-13")
    )
    assertEquals(
      QifStatement.parse(qif("31/02/2026", "5/2026", "a/b/c"), Some(DateOrder.DayFirst)).errors,
      List(
        "line 2: invalid date 31/02/2026",
        "line 6: invalid date 5/2026",
        "line 10: invalid date a/b/c"
      )
    )
  }

  test("QIF: refused, several accounts, investments, and no sections") {
    assertEquals(
      QifStatement.parse(qif("13/01/2026") + qif("13/01/2026"), None).errors,
      List("the file has several accounts, import one at a time")
    )
    List("!Type:Invst\nD13/01/2026\n^", "D13/01/2026\nT1\nPA\n^", "").foreach(text =>
      assertEquals(
        QifStatement.parse(text, None).errors,
        List("the file has no section of a bank account, cash or a credit card")
      )
    )
  }

}
