package moneystack.model.accounting

import java.time.LocalDate

import zio.json.*

import moneystack.model.money.Quantity
import moneystack.model.Frequency
import io.github.iltotore.iron.zioJson.given

/**
  * The request and response shapes of drafts awaiting approval and recurring documents.
  */
object WorkflowApi {

  final case class DraftView(draft: Draft, document: TradeApi.NewDocument)

  /**
    * `document.date` and `dueDate` give the first issue and its payment terms; later issues keep
    * the same gap.
    */
  final case class NewRecurringDocument(
      every: Frequency,
      interval: Option[Int],
      endDate: Option[LocalDate],
      maxOccurrences: Option[Int],
      document: TradeApi.NewDocument
  )

  final case class RecurringDocumentView(
      recurringDocument: RecurringDocument,
      document: TradeApi.NewDocument,
      nextDue: Option[LocalDate]
  )

  final case class RunReport(issued: List[DocumentId], failed: List[(RecurringDocumentId, String)])

  /**
    * JSON for stored document requests. Quantities and rates must be positive, as on the wire.
    */
  object Payload {

    // As decoders and not as codecs: iron has a decoder for these types too, without the check, and a codec would lose
    // against it
    private given JsonDecoder[Quantity] = JsonDecoder.scalaBigDecimal.mapOrFail(Quantity.positive)

    private given JsonDecoder[ExchangeRate] =
      JsonDecoder.scalaBigDecimal.mapOrFail(ExchangeRate.positive)

    private given JsonCodec[TradeApi.NewLine] = DeriveJsonCodec.gen[TradeApi.NewLine]

    val codec: JsonCodec[TradeApi.NewDocument] = DeriveJsonCodec.gen[TradeApi.NewDocument]

    def write(newDocument: TradeApi.NewDocument): String =
      codec.encoder.encodeJson(newDocument, None).toString

    def read(text: String): Either[LedgerError, TradeApi.NewDocument] =
      codec.decoder.decodeJson(text).left.map(LedgerError.InvalidDraft(_))

  }

}
