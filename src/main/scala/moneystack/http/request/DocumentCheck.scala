package moneystack.http.request

import java.math.MathContext

import com.github.plokhotnyuk.jsoniter_scala.core.{JsonReader, JsonValueCodec, JsonWriter}
import moneystack.model.{InputLimits, JsonCodecs}
import moneystack.model.money.DecimalText
import resourceserver.model.JsonReader as LegacyReader

/**
  * Walk the tokens without allocating a JSON tree. Keep the original diagnostics on failure.
  */
private[request] object DocumentCheck extends JsonValueCodec[Unit] {

  def validate(bytes: Array[Byte]): Either[String, Unit] =
    JsonCodecs
      .read[Unit](bytes)(using this)
      .orElse(
        LegacyReader.readTree(bytes).flatMap(InputLimits.document)
      )

  def nullValue: Unit                                  = ()
  def encodeValue(value: Unit, out: JsonWriter): Unit  = out.encodeError("input only")
  def decodeValue(in: JsonReader, default: Unit): Unit = check(in, 0)

  private def check(in: JsonReader, depth: Int): Unit = {
    val token = in.nextToken()
    if (token == '{' || token == '[') {
      if (depth >= 32) in.decodeError("too deeply nested")
      val obj = token == '{'
      val end = if (obj) '}'.toByte else ']'.toByte
      if (!in.isNextToken(end)) {
        in.rollbackToken()
        var more = true
        while (more) {
          if (obj && InputLimits.text(in.readKeyAsString()).isLeft) in.decodeError("invalid key")
          check(in, depth + 1)
          more = in.isNextToken(',')
        }
        if (!in.isCurrentToken(end)) in.decodeError("unexpected delimiter")
      }
    } else if (token == 'n') in.readNullOrError((), "expected null")
    else {
      in.rollbackToken()
      if (token == '"') {
        val value = in.readString(null.asInstanceOf[String])
        if (InputLimits.stringValue(value).isLeft) in.decodeError("invalid text")
      } else if (token == 't' || token == 'f') {
        val _ = in.readBoolean()
      } else {
        if (depth == 0) in.decodeError("unexpected top-level number")
        val value =
          in.readBigDecimal(null.asInstanceOf[BigDecimal], MathContext.UNLIMITED, 256, 256)
        if (DecimalText.inRange(value).isEmpty) in.decodeError("invalid number")
      }
    }
  }

}
