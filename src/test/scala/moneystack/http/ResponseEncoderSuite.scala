package moneystack.http

import java.time.{Instant, LocalDate, YearMonth}
import java.util.UUID

import moneystack.http.response.ResponseEncoder
import com.github.plokhotnyuk.jsoniter_scala.core.writeToString
import moneystack.model.money.CurrencyCode
import moneystack.model.Title
import resourceserver.model.jose.Subject

class ResponseEncoderSuite extends munit.FunSuite {

  private val id   = new UUID(0L, 1L)
  private val date = LocalDate.of(2026, 1, 1)

  private def json[A: ResponseEncoder](value: A): String = writeToString(value)

  test("input validation rejects unpaired surrogates before writing UTF-8 responses") {
    import moneystack.model.InputLimits
    val high = Character.MIN_HIGH_SURROGATE
    val low  = Character.MIN_LOW_SURROGATE
    assert(InputLimits.text(s"x$high").isLeft)
    assert(InputLimits.text(s"x${high}y").isLeft)
    assert(InputLimits.text(s"x$low").isLeft)
    assertEquals(InputLimits.text("x💰y"), Right("x💰y"))
  }

  test("budget rules retain their tags, empty arrays and escaped text") {
    import moneystack.http.response.budget.given
    import moneystack.model.budget.*
    val rule = Rule(
      RuleId.assume(id),
      Subject.assume("anna"),
      Title.assume("€ \"A\""),
      0,
      true,
      false,
      List(RuleCondition.Kind(TransactionKind.Expense)),
      List(Action.AddTags(Nil)),
      0L,
      Instant.EPOCH
    )
    assertEquals(
      json(List(rule)),
      raw"""[{"id":"$id","name":"€ \"A\"","position":0,"enabled":true,"matchAll":false,"conditions":[{"field":"type","operator":"equals","value":"expense"}],"actions":[{"type":"add_tags","tagIds":[]}],"matchCount":0,"createdAt":"1970-01-01T00:00:00Z"}]"""
    )
  }

  test("an answer inside another one leaves out the same fields") {
    import moneystack.http.response.budget.given
    import moneystack.model.budget.*
    val tagged = DefaultTags(
      Category(
        CategoryId.assume(id),
        Subject.assume("anna"),
        Title.assume("Food"),
        CategoryKind.Expense,
        None,
        None,
        false
      ),
      0
    )
    assertEquals(
      json(tagged),
      s"""{"category":{"id":"$id","name":"Food","kind":"expense","archived":false,"defaultTags":[]},"updated":0}"""
    )
  }

  test("journal entries flatten the header, omit absent fields and retain empty lines") {
    import moneystack.http.response.accounting.given
    import moneystack.model.accounting.*
    val header = JournalHeader(
      JournalEntryId.assume(id),
      date,
      None,
      None,
      CurrencyCode.USD,
      ExchangeRate.One,
      JournalSource.BillPayment,
      None,
      None,
      Instant.EPOCH
    )
    assertEquals(
      json(JournalEntry(header, Nil)),
      s"""{"id":"$id","date":"2026-01-01","currency":"USD","exchangeRate":1,"source":"bill_payment","createdAt":"1970-01-01T00:00:00Z","lines":[]}"""
    )
  }

  test("portfolio income preserves decimal precision and named tuple fields") {
    import moneystack.http.response.portfolio.given
    import moneystack.model.portfolio.*
    val amount = BigDecimal("12345678901234.1234567891")
    val report = IncomeSummary(amount, amount, 0, List(YearMonth.from(date) -> amount), Nil, amount)
    assertEquals(
      json(report),
      s"""{"total":$amount,"dividends":$amount,"interest":0,"byMonth":[{"month":"2026-01","amount":$amount}],"byAsset":[],"trailingTwelveMonths":$amount}"""
    )
  }

}
