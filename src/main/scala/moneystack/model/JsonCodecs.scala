package moneystack.model

import java.nio.{ByteBuffer, CharBuffer}
import java.nio.charset.StandardCharsets.UTF_8

import com.github.plokhotnyuk.jsoniter_scala.core.{
  readFromArray,
  readFromString,
  JsonReader,
  JsonReaderException,
  JsonValueCodec,
  JsonWriter,
  ReaderConfig
}
import com.github.plokhotnyuk.jsoniter_scala.macros.{CodecMakerConfig, JsonCodecMaker}

/**
  * JSON for incoming and stored documents. Never include payloads in errors.
  */
private[moneystack] object JsonCodecs {

  private val config =
    ReaderConfig.withAppendHexDumpToParseException(false).withCheckForEndOfInput(true)

  // Parse every digit before applying Scala's normal arithmetic context. Keeping UNLIMITED on
  // the result would make e.g. a 1-for-3 split throw on division.
  given decimal: JsonValueCodec[BigDecimal] with {

    def nullValue: BigDecimal = null.asInstanceOf[BigDecimal]

    def decodeValue(in: JsonReader, default: BigDecimal): BigDecimal = {
      val exact = in.readBigDecimal(nullValue, java.math.MathContext.UNLIMITED, 256, 256)
      BigDecimal(exact.bigDecimal)
    }

    def encodeValue(value: BigDecimal, out: JsonWriter): Unit = out.writeVal(value)

  }

  given keyed[A](using keys: KeyedEnum[A]): JsonValueCodec[A] = text(keys.parse, keys.render)

  def text[A](parse: String => Either[String, A], render: A => String): JsonValueCodec[A] =
    new JsonValueCodec[A] {
      def nullValue: A                               = null.asInstanceOf[A]
      def decodeValue(in: JsonReader, default: A): A =
        parse(in.readString("")).fold(_ => in.decodeError("unknown value"), identity)
      def encodeValue(value: A, out: JsonWriter): Unit = out.writeVal(render(value))
    }

  /**
    * For a number whose type has a check that its iron rule doesn't have.
    */
  def positive[A](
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

  // Keep fields with empty collections and default values when writing persisted documents.
  inline def stored[A]: JsonValueCodec[A] = JsonCodecMaker.make[A](
    CodecMakerConfig
      .withTransientEmpty(false)
      .withTransientDefault(false)
      .withRequireCollectionFields(true)
      .withBigDecimalPrecision(0)
      .withBigDecimalScaleLimit(256)
      .withBigDecimalDigitsLimit(256)
  )

  def readStored[A: JsonValueCodec](text: String): Either[String, A] =
    try Right(readFromString[A](text, config))
    catch { case _: JsonReaderException => Left("Invalid stored JSON") }

  inline def decoder[A]: JsonValueCodec[A] = JsonCodecMaker.make[A](
    CodecMakerConfig
      .withDecodingOnly(true)
      .withTransientEmpty(false)
      .withRequireCollectionFields(true)
      .withBigDecimalPrecision(0)
      .withBigDecimalScaleLimit(256)
      .withBigDecimalDigitsLimit(256)
  )

  // Provider codecs skip fields we don't use. Check even their strings, without retaining the text.
  def provider[A: JsonValueCodec](bytes: Array[Byte]): Either[String, A] =
    if (validUtf8(bytes)) read(bytes) else Left("Should be UTF-8")

  private def validUtf8(bytes: Array[Byte]): Boolean = {
    var i = 0
    while (i < bytes.length && bytes(i) >= 0) i += 1
    if (i == bytes.length) true
    else {
      val source  = ByteBuffer.wrap(bytes, i, bytes.length - i)
      val buffer  = CharBuffer.allocate(1024)
      val decoder = UTF_8.newDecoder()
      var result  = decoder.decode(source, buffer, true)
      while (result.isOverflow)
        result = decoder.decode(source, buffer.clear(), true)
      result.isUnderflow
    }
  }

  def read[A: JsonValueCodec](bytes: Array[Byte]): Either[String, A] =
    if (extremeExponent(bytes)) Left("A number is too large or too small")
    else decode(bytes)

  def decode[A: JsonValueCodec](bytes: Array[Byte]): Either[String, A] =
    try Right(readFromArray[A](bytes, config))
    catch { case _: JsonReaderException => Left("Invalid JSON document") }

  // Match the resource server's exponent limit, including numbers in skipped fields.
  private def extremeExponent(bytes: Array[Byte]): Boolean = {
    var i      = 0
    var quoted = false
    while (i < bytes.length) {
      val c = bytes(i)
      if (c == '"') quoted = !quoted
      else if (quoted && c == '\\') i += 1
      else if (!quoted && (c == 'e' || c == 'E') && i > 0 && digit(bytes(i - 1))) {
        var j = i + 1
        if (j < bytes.length && (bytes(j) == '+' || bytes(j) == '-')) j += 1
        while (j < bytes.length && bytes(j) == '0') j                   += 1
        if (j + 2 < bytes.length && digit(bytes(j)) && digit(bytes(j + 1)) && digit(bytes(j + 2)))
          return true
      }
      i += 1
    }
    false
  }

  private def digit(c: Byte): Boolean = c >= '0' && c <= '9'

}
