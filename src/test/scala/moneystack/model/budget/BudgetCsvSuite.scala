package moneystack.model.budget

import java.util.UUID

import Fixtures.*

class BudgetCsvSuite extends munit.FunSuite {

  test("signed amounts pick the kind; explicit types win; descriptions stand in for titles") {
    val parsedStatement = BudgetCsv.parse(
      """Date,Description,Amount,Category
        |2026-03-01,Salary,"2,500.00",Salary
        |2026-03-02,Coffee,-4.5,Dining
        |2026-03-03,Refund,12.00,
        |""".stripMargin
    )
    assertEquals(parsedStatement.errors, Nil)
    assertEquals(
      parsedStatement.rows.map(r => (r.kind, r.amountMinor)),
      List(
        TransactionKind.Income  -> 250_000L,
        TransactionKind.Expense -> 450L,
        TransactionKind.Income  -> 1_200L
      )
    )
    assertEquals(parsedStatement.rows.map(_.category), List(Some("Salary"), Some("Dining"), None))
    val typed = BudgetCsv.parse("date,title,amount,type\n2026-03-01,Gift,10,expense")
    assertEquals(typed.rows.head.kind, TransactionKind.Expense)
  }

  test("errors name the line; transfers and zero amounts are refused") {
    val parsedStatement =
      BudgetCsv.parse("date,title,amount,type\n2026-02-30,a,1,\n2026-03-01,b,0,\n2026-03-01,c,5,transfer\n2026-03-01,,5,")
    assertEquals(parsedStatement.errors.size, 4)
    assert(parsedStatement.errors.forall(_.startsWith("line ")))
    assertEquals(BudgetCsv.parse("date,amount\n").errors, List("missing columns: description"))
  }

  test("a key never changes, because stored ones have to be found again") {
    val statementRow = BudgetCsv.parse("date,title,amount\n2026-03-01,Coffee Shop,-4.50").rows.head
    // echo -n '00000000-0000-0001-0000-000000000001|2026-03-01|expense|450|coffee shop' | shasum -a 256
    assertEquals(
      statementRow.key(BudgetAccountId.assume(UUID(1L, 1L))),
      "5784e1e23040206f63995f30b95584d7068d4c8763dda4e88052187953e1450d"
    )
  }

  test("keys ignore title case and spacing; export quotes awkward cells") {
    val budgetAccountId   = BudgetAccountId.assume(UUID.randomUUID())
    val firstStatementRow =
      BudgetCsv.parse("date,title,amount\n2026-03-01,Coffee Shop,-4.50").rows.head
    val secondStatementRow =
      BudgetCsv.parse("date,title,amount\n2026-03-01, coffee shop ,-4.5").rows.head
    assertEquals(firstStatementRow.key(budgetAccountId), secondStatementRow.key(budgetAccountId))

    val checking = budgetAccount()
    val lunch    =
      transaction(
        checking,
        TransactionKind.Expense,
        1234,
        date(3, 1),
        title = "Lunch, with \"Ann\""
      )
    val out =
      BudgetCsv.write(List(lunch), Map(checking.id -> checking), Map.empty, Map.empty, Map.empty)
    assert(out.linesIterator.next().startsWith("date,type,account,amount"))
    assert(out.contains("12.34"))
    assert(out.contains("\"Lunch, with \"\"Ann\"\"\""))
  }

  test("a text that a spreadsheet would run is exported as text, and imported as it was") {
    val checking = budgetAccount()
    val texts    = List("=1+1", "+1", "-1", "@A1", "\uFF1D1", "'=1", "'plain", "a=b")
    val out      = BudgetCsv.write(
      texts.map(text =>
        transaction(checking, TransactionKind.Expense, 100, date(3, 1), title = text)
      ),
      Map(checking.id -> checking),
      Map.empty,
      Map.empty,
      Map.empty
    )
    val titles = out.linesIterator.drop(1).map(_.split(",")(7)).toList
    assertEquals(
      titles,
      List("'=1+1", "'+1", "'-1", "'@A1", "'\uFF1D1", "'=1", "'plain", "a=b")
    )
    assertEquals(
      BudgetCsv.parse(out).rows.map(_.title: String),
      List("=1+1", "+1", "-1", "@A1", "\uFF1D1", "=1", "'plain", "a=b")
    )
  }

  test("amounts as banks export them") {
    val cases = List(
      "1234.56"     -> Some("1234.56"),
      "-12"         -> Some("-12"),
      "+12"         -> Some("12"),
      "(1,234.56)"  -> Some("-1234.56"),
      "1234.56 DR"  -> Some("-1234.56"),
      "1234.56 CR"  -> Some("1234.56"),
      "50.00dr."    -> Some("-50.00"),
      "-5.00 DR"    -> None,         // a sign and DR contradict each other
      "€1.234,56"   -> Some("1234.56"),
      "$-5.00"      -> Some("-5.00"),
      "\u221242.10" -> Some("-42.10"),
      "1 234,5"     -> Some("1234.5"),
      "3,250,000"   -> Some("3250000"),
      "1.500.000"   -> Some("1500000"),
      "1,234"       -> Some("1234"), // as this importer always read it
      "12,5"        -> Some("12.5"),
      "1,23,456"    -> None,
      "12abc"       -> None,
      ""            -> None
    )
    cases.foreach { case (in, out) =>
      assertEquals(BudgetCsv.amount(in), out.map(BigDecimal(_)), in)
    }
  }

}
