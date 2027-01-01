package moneystack.http.request.accounting

import zio.json.*

import moneystack.model.JsonCodecs
import com.github.plokhotnyuk.jsoniter_scala.core.{writeToString, JsonValueCodec}
import io.github.iltotore.iron.jsoniter.given
import moneystack.model.accounting.*
import moneystack.model.error.LedgerError
import moneystack.model.money.Quantity
import io.github.iltotore.iron.zioJson.given

/**
  * JSON for stored document requests. Quantities and rates must be positive, as on the wire.
  */
object DocumentPayload {

  // As decoders and not as codecs: iron has a decoder for these types too, without the check, and a codec would lose
  // against it
  private given JsonDecoder[Quantity] = JsonDecoder.scalaBigDecimal.mapOrFail(Quantity.positive)

  private given JsonDecoder[ExchangeRate] =
    JsonDecoder.scalaBigDecimal.mapOrFail(ExchangeRate.positive)

  private given JsonCodec[NewLine] = DeriveJsonCodec.gen[NewLine]

  val codec: JsonCodec[NewDocument] = DeriveJsonCodec.gen[NewDocument]

  private given JsonValueCodec[NewDocument] = JsonCodecs.stored[NewDocument]

  def write(newDocument: NewDocument): String =
    writeToString(newDocument)

  def read(text: String): Either[LedgerError, NewDocument] =
    JsonCodecs
      .readStored[NewDocument](text)
      .orElse(codec.decoder.decodeJson(text))
      .left
      .map(LedgerError.InvalidDraft(_))

}
