package moneystack.http.request

import java.nio.charset.StandardCharsets.UTF_8
import java.time.LocalDate

import moneystack.http.request.accounting.{ImportBankTransactionsRequest, given}
import moneystack.http.request.portfolio.{
  ImportClosePricesRequest,
  ImportQuotesRequest,
  SaveActivityRequest,
  SetCategoryWeightsRequest,
  given
}
import moneystack.model.{InputLimits, JsonCodecs}
import moneystack.model.portfolio.{ActivityType, ClosePrice}
import resourceserver.model.JsonReader

class RequestDecoderSuite extends munit.FunSuite {

  private val prices             = summon[RequestDecoder[ImportClosePricesRequest]]
  private def read(text: String) = prices.read(text.getBytes(UTF_8)).map(_.prices)

  test("bulk requests accept bare arrays and reject object envelopes") {
    def check[A](field: String)(using decoder: RequestDecoder[A]): Unit = {
      assert(decoder.read("[]".getBytes(UTF_8)).isRight)
      assert(decoder.read(s"""{"$field":[]}""".getBytes(UTF_8)).isLeft)
    }
    check[ImportFxRatesRequest]("rates")
    check[ImportClosePricesRequest]("prices")
    check[ImportQuotesRequest]("quotes")
    check[SetCategoryWeightsRequest]("weights")
    check[ImportBankTransactionsRequest]("transactions")
  }

  test("bulk prices keep all decimal places and do not confuse missing fields with zero") {
    val amount = BigDecimal("12345678901234.1234567891")
    assertEquals(
      read(s"""[{"date":"2026-01-01","close":$amount}]"""),
      Right(List(ClosePrice(LocalDate.of(2026, 1, 1), amount)))
    )
    assert(read("""[{"date":"2026-01-01"}]""").isLeft)
    assert(read("""[{"date":"2026-01-01","close":1,"close":2}]""").isLeft)
    assert(read("[] false").isLeft)
    assert(read("""[{"date":"2026-01-01","close":null}]""").isLeft)
    val precise = "1.123456789012345678901234567890123456789"
    val doc     = s"""[{"date":"2026-01-01","close":$precise}]"""
    val close   = read(doc).fold(fail(_), identity).head.close
    val old     = JsonReader.read[List[ClosePrice]](doc).fold(fail(_), identity).head.close
    assertEquals(close.bigDecimal.toPlainString, precise)
    assertEquals(close / 3, old / 3)
  }

  test("unknown fields still undergo text, date, depth, number and UTF-8 checks") {
    def extra(value: String) = s"""[{"date":"2026-01-01","close":10,"extra":$value}]"""
    val deep                 = "[" * 31 + "0" + "]" * 31
    for (
      value <- List(
                 deep,
                 "1e-100",
                 "1e000100",
                 "0e-100",
                 "1e14",
                 "1e-11",
                 "\"1800-01-01\"",
                 "\"+999999999-12-31\"",
                 "\"\\u0000\"",
                 "\"\\ud800\"",
                 "{\"\\u0000\":1}"
               )
    )
      assert(read(extra(value)).isLeft, value)
    val invalid = extra("\"~\"").getBytes(UTF_8)
    invalid(invalid.indexOf('~'.toByte)) = 0xff.toByte
    assert(prices.read(invalid).isLeft)
    assert(read(extra("""[false,null,{"key":"💰1e100"},true,[],{}]""")).isRight)
  }

  test("the token walk agrees with document validation for valid JSON") {
    for (
      value <- List(
                 "null",
                 "0",
                 "-1.234",
                 "1e-10",
                 "1e-11",
                 "0e99",
                 "1e99",
                 "\"hello\"",
                 "\"2020-02-29\"",
                 "\"1700-01-01\"",
                 "true",
                 "false",
                 "[]",
                 "{}",
                 "[1,2,3]",
                 "{\"a\":[null,false]}"
               )
    ) {
      val bytes = value.getBytes(UTF_8)
      assertEquals(
        JsonCodecs.read[Unit](bytes)(using DocumentCheck).isRight,
        JsonReader.readTree(bytes).flatMap(InputLimits.document).isRight,
        value
      )
    }
  }

  test(
    "keyed enums, optional fields, Iron constraints and case-insensitive names survive decoding"
  ) {
    val activity                               = summon[RequestDecoder[SaveActivityRequest]]
    def decode(currency: String, kind: String) = activity.read(
      s"""{"accountId":"00000000-0000-0000-0000-000000000001","date":"2026-01-01","currency":"$currency","kind":"$kind","note":null}"""
        .getBytes(UTF_8)
    )
    assert(
      decode("USD", "TRANSFER_IN").exists(a => a.kind == ActivityType.TransferIn && a.note.isEmpty)
    )
    assert(decode("usd", "buy").isLeft)
    assert(decode("USD", "unknown").isLeft)
    val weights = summon[RequestDecoder[SetCategoryWeightsRequest]]
    assert(weights.read("""[{"category":"A","weightBps":-1}]""".getBytes(UTF_8)).isLeft)
  }

  test("sensitive provider documents do not appear in parse errors") {
    given com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec[List[Long]] =
      JsonCodecs.decoder[List[Long]]
    val problem = JsonCodecs.read[List[Long]]("""["private-token"]""".getBytes(UTF_8))
    assert(problem.left.exists(!_.contains("private-token")))
  }

  test("accounting drafts keep positive rates and quantities across both readers") {
    import moneystack.http.request.accounting.{SaveDocumentRequest, given}
    import moneystack.model.accounting.DocumentPayload
    val decoder                               = summon[RequestDecoder[SaveDocumentRequest]]
    def draft(rate: String, quantity: String) =
      s"""{"contactId":"00000000-0000-0000-0000-000000000001","date":"2026-01-01","exchangeRate":$rate,"lines":[{"quantity":$quantity}]}"""
    val text  = draft("1.2345678901", "2.5")
    val value = decoder.read(text.getBytes(UTF_8)).fold(fail(_), _.toDocumentInput)
    assertEquals(value.lines.head.quantity.value, BigDecimal("2.5"))
    assertEquals(value.exchangeRate.map[BigDecimal](_.value), Some(BigDecimal("1.2345678901")))
    assert(
      DocumentPayload.codec.decoder.decodeJson(DocumentPayload.write(value)).exists(_.equals(value))
    )
    assert(
      DocumentPayload
        .read(DocumentPayload.codec.encoder.encodeJson(value, None).toString)
        .exists(_.equals(value))
    )
    for (invalid <- List(draft("0", "1"), draft("1", "-1"), draft("1", "null"))) {
      assert(decoder.read(invalid.getBytes(UTF_8)).isLeft)
      assert(DocumentPayload.read(invalid).isLeft)
    }
  }

  test("null and malformed rule conditions cannot reach the service") {
    import moneystack.http.request.budget.{CreateRuleRequest, given}
    for (condition <- List("null", "{}", """{"field":"account"}""")) {
      val text = s"""{"name":"A","conditions":[$condition],"actions":[]}"""
      assert(summon[RequestDecoder[CreateRuleRequest]].read(text.getBytes(UTF_8)).isLeft)
    }
  }

}
