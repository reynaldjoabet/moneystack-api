package moneystack.http.request

import zio.json.{DeriveJsonDecoder, JsonDecoder}

import moneystack.model.JsonCodecs.decimal
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import moneystack.model.money.FxQuote
import moneystack.model.JsonCodecs
import resourceserver.model.JsonReader as LegacyReader

/**
  * Validate the whole document, including fields the target class does not consume.
  */
trait RequestDecoder[A] { self =>

  protected def decode(bytes: Array[Byte]): Either[String, A]

  final def read(bytes: Array[Byte]): Either[String, A] =
    DocumentCheck.validate(bytes).flatMap(_ => decode(bytes))

  final def map[B](f: A => B): RequestDecoder[B] = mapOrFail(a => Right(f(a)))

  final def mapOrFail[B](check: A => Either[String, B]): RequestDecoder[B] = new RequestDecoder[B] {
    protected def decode(bytes: Array[Byte]): Either[String, B] = self.decode(bytes).flatMap(check)
  }

}

object RequestDecoder {

  inline def derived[A: scala.deriving.Mirror.Of]: RequestDecoder[A] =
    direct[A](JsonCodecs.decoder[A])(using DeriveJsonDecoder.gen[A])

  // Preserve field-level errors and representations accepted by existing clients.
  def direct[A: JsonDecoder](codec: JsonValueCodec[A]): RequestDecoder[A] = new RequestDecoder[A] {
    protected def decode(bytes: Array[Byte]): Either[String, A] =
      JsonCodecs.decode[A](bytes)(using codec).orElse(LegacyReader.read[A](bytes))
  }

  given rates: RequestDecoder[ImportFxRatesRequest] = {
    import io.github.iltotore.iron.jsoniter.given
    direct(JsonCodecs.decoder[List[FxQuote]]).map(ImportFxRatesRequest.apply)
  }

}
