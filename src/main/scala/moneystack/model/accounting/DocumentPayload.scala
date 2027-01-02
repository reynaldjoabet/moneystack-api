package moneystack.model.accounting

import zio.json.*

import moneystack.model.JsonCodecs
import com.github.plokhotnyuk.jsoniter_scala.core.{writeToString, JsonValueCodec}
import io.github.iltotore.iron.jsoniter.given
import moneystack.model.error.LedgerError
import moneystack.model.money.Quantity
import io.github.iltotore.iron.zioJson.given

/**
  * JSON of drafts and recurring documents, as they are stored. Quantities and rates must be
  * positive, as in a request.
  */
object DocumentPayload {

  // As decoders and not as codecs: iron has a decoder for these types too, without the check, and a codec would lose
  // against it
  private given JsonDecoder[Quantity] = JsonDecoder.scalaBigDecimal.mapOrFail(Quantity.positive)

  private given JsonDecoder[ExchangeRate] =
    JsonDecoder.scalaBigDecimal.mapOrFail(ExchangeRate.positive)

  // And these, or iron's codecs without the check would be used
  private given JsonValueCodec[Quantity]     = JsonCodecs.positive(Quantity.positive, _.value)
  private given JsonValueCodec[ExchangeRate] = JsonCodecs.positive(ExchangeRate.positive, _.value)

  private given JsonCodec[NewDocumentLine] = DeriveJsonCodec.gen[NewDocumentLine]

  val codec: JsonCodec[DocumentInput] = DeriveJsonCodec.gen[DocumentInput]

  private given JsonValueCodec[DocumentInput] = JsonCodecs.stored[DocumentInput]

  def write(documentInput: DocumentInput): String =
    writeToString(documentInput)

  def read(text: String): Either[LedgerError, DocumentInput] =
    JsonCodecs
      .readStored[DocumentInput](text)
      .orElse(codec.decoder.decodeJson(text))
      .left
      .map(LedgerError.InvalidDraft(_))

}
