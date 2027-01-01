package moneystack.http.request.accounting

import zio.json.*

import moneystack.http.request.RequestDecoder
import moneystack.model.accounting.*
import moneystack.model.money.Quantity
import moneystack.model.JsonCodecs
import moneystack.model.JsonCodecs.decimal
import moneystack.model.JsonCodecs.keyed
import com.github.plokhotnyuk.jsoniter_scala.core.{JsonReader, JsonValueCodec, JsonWriter}
import io.github.iltotore.iron.jsoniter.given
import io.github.iltotore.iron.zioJson.given

private def positive[A](
    check: BigDecimal => Either[String, A],
    valueOf: A => BigDecimal
): JsonValueCodec[A] =
  new JsonValueCodec[A] {
    def nullValue: A                               = null.asInstanceOf[A]
    def decodeValue(in: JsonReader, default: A): A = {
      val number = decimal.decodeValue(in, decimal.nullValue)
      check(number).fold(_ => in.decodeError("expected a positive decimal"), identity)
    }
    def encodeValue(value: A, out: JsonWriter): Unit = out.writeVal(valueOf(value))
  }

private given JsonValueCodec[ExchangeRate] = positive(ExchangeRate.positive, _.value)
private given JsonValueCodec[Quantity]     = positive(Quantity.positive, _.value)
private given JsonValueCodec[AccountType]  = JsonCodecs.text(AccountType.parse, AccountType.render)
private given JsonValueCodec[Side]         = JsonCodecs.text(Side.parse, Side.render)
private given JsonValueCodec[ContactKind]  = JsonCodecs.text(ContactKind.parse, ContactKind.render)
private given JsonValueCodec[ItemKind]     = JsonCodecs.text(ItemKind.parse, ItemKind.render)

private given JsonValueCodec[BankRuleField] =
  JsonCodecs.text(BankRuleField.parse, BankRuleField.render)

private given JsonValueCodec[BankRuleOperator] =
  JsonCodecs.text(BankRuleOperator.parse, BankRuleOperator.render)

private given JsonValueCodec[BankRuleApplyTo] =
  JsonCodecs.text(BankRuleApplyTo.parse, BankRuleApplyTo.render)

private given JsonValueCodec[Conjunction] = JsonCodecs.text(Conjunction.parse, Conjunction.render)

/**
  * Positive-only decimals; the refined types themselves only carry `Pure`.
  */
given JsonDecoder[ExchangeRate] = JsonDecoder.scalaBigDecimal.mapOrFail(ExchangeRate.positive)

given JsonDecoder[Quantity] = JsonDecoder.scalaBigDecimal.mapOrFail(Quantity.positive)

given JsonDecoder[BankRuleCondition] = DeriveJsonDecoder.gen[BankRuleCondition]

given RequestDecoder[CreateLedgerAccountBody] = RequestDecoder.derived[CreateLedgerAccountBody]

given RequestDecoder[DateBody] = RequestDecoder.derived[DateBody]

given JsonDecoder[JournalLine] = DeriveJsonDecoder.gen[JournalLine]

given RequestDecoder[PostJournalBody] = RequestDecoder.derived[PostJournalBody]

given RequestDecoder[SetRateBody] = RequestDecoder.derived[SetRateBody]

given RequestDecoder[SetLockBody] = RequestDecoder.derived[SetLockBody]

given RequestDecoder[NewContact] = RequestDecoder.derived[NewContact]

given RequestDecoder[NewTaxRate] = RequestDecoder.derived[NewTaxRate]

given RequestDecoder[NewItem] = RequestDecoder.derived[NewItem]

given JsonDecoder[NewDocument]    = DocumentPayload.codec.decoder
given RequestDecoder[NewDocument] = RequestDecoder.direct(JsonCodecs.decoder[NewDocument])

given JsonDecoder[NewAllocation] = DeriveJsonDecoder.gen[NewAllocation]

given RequestDecoder[NewSettlement] = RequestDecoder.derived[NewSettlement]

given RequestDecoder[NewAdjustment] = RequestDecoder.derived[NewAdjustment]

given RequestDecoder[NewBankRule] = RequestDecoder.derived[NewBankRule]

given JsonDecoder[NewBankTransaction] =
  DeriveJsonDecoder.gen[NewBankTransaction]

given RequestDecoder[CategorizeBody] = RequestDecoder.derived[CategorizeBody]

given RequestDecoder[NewRecurringDocument] = RequestDecoder.derived[NewRecurringDocument]

given RequestDecoder[NewMovement] = RequestDecoder.derived[NewMovement]

given RequestDecoder[NewTransfer] = RequestDecoder.derived[NewTransfer]

given RequestDecoder[NewReconciliation] = RequestDecoder.derived[NewReconciliation]

given RequestDecoder[NoteBody] = RequestDecoder.derived[NoteBody]

given JsonDecoder[LineRef] = DeriveJsonDecoder.gen[LineRef]

given RequestDecoder[ClearBody] = RequestDecoder.derived[ClearBody]

given newBankTransactionRows: RequestDecoder[List[NewBankTransaction]] =
  RequestDecoder.direct(JsonCodecs.decoder[List[NewBankTransaction]])
