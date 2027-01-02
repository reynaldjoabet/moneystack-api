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

given RequestDecoder[CreateLedgerAccountRequest] =
  RequestDecoder.derived[CreateLedgerAccountRequest]

given RequestDecoder[ReversePostingRequest] = RequestDecoder.derived[ReversePostingRequest]

given JsonDecoder[JournalLine] = DeriveJsonDecoder.gen[JournalLine]

given RequestDecoder[PostJournalEntryRequest] = RequestDecoder.derived[PostJournalEntryRequest]

given RequestDecoder[SetExchangeRateRequest] = RequestDecoder.derived[SetExchangeRateRequest]

given RequestDecoder[SetLedgerLockRequest] = RequestDecoder.derived[SetLedgerLockRequest]

given RequestDecoder[CreateContactRequest] = RequestDecoder.derived[CreateContactRequest]

given RequestDecoder[CreateTaxRateRequest] = RequestDecoder.derived[CreateTaxRateRequest]

given RequestDecoder[CreateItemRequest] = RequestDecoder.derived[CreateItemRequest]

given JsonDecoder[SaveDocumentRequest] = DocumentPayload.codec.decoder

given RequestDecoder[SaveDocumentRequest] =
  RequestDecoder.direct(JsonCodecs.decoder[SaveDocumentRequest])

given JsonDecoder[NewAllocation] = DeriveJsonDecoder.gen[NewAllocation]

given RequestDecoder[CreateSettlementRequest] = RequestDecoder.derived[CreateSettlementRequest]

given RequestDecoder[CreateAdjustmentRequest] = RequestDecoder.derived[CreateAdjustmentRequest]

given RequestDecoder[CreateBankRuleRequest] = RequestDecoder.derived[CreateBankRuleRequest]

given JsonDecoder[NewBankTransaction] =
  DeriveJsonDecoder.gen[NewBankTransaction]

given RequestDecoder[CategorizeBankTransactionRequest] =
  RequestDecoder.derived[CategorizeBankTransactionRequest]

given RequestDecoder[CreateRecurringDocumentRequest] =
  RequestDecoder.derived[CreateRecurringDocumentRequest]

given RequestDecoder[CreateMovementRequest] = RequestDecoder.derived[CreateMovementRequest]

given RequestDecoder[CreateTransferRequest] = RequestDecoder.derived[CreateTransferRequest]

given RequestDecoder[CreateReconciliationRequest] =
  RequestDecoder.derived[CreateReconciliationRequest]

given RequestDecoder[CreateDocumentEventRequest] =
  RequestDecoder.derived[CreateDocumentEventRequest]

given JsonDecoder[LineRef] = DeriveJsonDecoder.gen[LineRef]

given RequestDecoder[SetReconciliationLinesClearedRequest] =
  RequestDecoder.derived[SetReconciliationLinesClearedRequest]

given newBankTransactionRows: RequestDecoder[ImportBankTransactionsRequest] =
  RequestDecoder
    .direct(JsonCodecs.decoder[List[NewBankTransaction]])
    .map(ImportBankTransactionsRequest.apply)
