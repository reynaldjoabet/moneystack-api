package moneystack.http.request.accounting

import zio.json.*

import moneystack.model.accounting.*
import moneystack.model.money.Quantity
import io.github.iltotore.iron.zioJson.given

/**
  * Positive-only decimals; the refined types themselves only carry `Pure`.
  */
given JsonDecoder[ExchangeRate] = JsonDecoder.scalaBigDecimal.mapOrFail(ExchangeRate.positive)

given JsonDecoder[Quantity] = JsonDecoder.scalaBigDecimal.mapOrFail(Quantity.positive)

given JsonDecoder[BankRuleCondition] = DeriveJsonDecoder.gen[BankRuleCondition]

given JsonDecoder[CreateLedgerAccountBody] = DeriveJsonDecoder.gen[CreateLedgerAccountBody]

given JsonDecoder[DateBody] = DeriveJsonDecoder.gen[DateBody]

given JsonDecoder[JournalLine] = DeriveJsonDecoder.gen[JournalLine]

given JsonDecoder[PostJournalBody] = DeriveJsonDecoder.gen[PostJournalBody]

given JsonDecoder[SetRateBody] = DeriveJsonDecoder.gen[SetRateBody]

given JsonDecoder[SetLockBody] = DeriveJsonDecoder.gen[SetLockBody]

given JsonDecoder[NewContact] = DeriveJsonDecoder.gen[NewContact]

given JsonDecoder[NewTaxRate] = DeriveJsonDecoder.gen[NewTaxRate]

given JsonDecoder[NewItem] = DeriveJsonDecoder.gen[NewItem]

given JsonDecoder[NewDocument] = DocumentPayload.codec.decoder

given JsonDecoder[NewAllocation] = DeriveJsonDecoder.gen[NewAllocation]

given JsonDecoder[NewSettlement] = DeriveJsonDecoder.gen[NewSettlement]

given JsonDecoder[NewAdjustment] = DeriveJsonDecoder.gen[NewAdjustment]

given JsonDecoder[NewBankRule] = DeriveJsonDecoder.gen[NewBankRule]

given JsonDecoder[NewBankTransaction] =
  DeriveJsonDecoder.gen[NewBankTransaction]

given JsonDecoder[CategorizeBody] = DeriveJsonDecoder.gen[CategorizeBody]

given JsonDecoder[NewRecurringDocument] =
  DeriveJsonDecoder.gen[NewRecurringDocument]

given JsonDecoder[NewMovement] = DeriveJsonDecoder.gen[NewMovement]

given JsonDecoder[NewTransfer] = DeriveJsonDecoder.gen[NewTransfer]

given JsonDecoder[NewReconciliation] = DeriveJsonDecoder.gen[NewReconciliation]

given JsonDecoder[NoteBody] = DeriveJsonDecoder.gen[NoteBody]

given JsonDecoder[LineRef] = DeriveJsonDecoder.gen[LineRef]

given JsonDecoder[ClearBody] = DeriveJsonDecoder.gen[ClearBody]
