package moneystack.http.response

import moneystack.model.KeyedEnum
import com.github.plokhotnyuk.jsoniter_scala.core.{JsonReader, JsonValueCodec}
import com.github.plokhotnyuk.jsoniter_scala.macros.{CodecMakerConfig, JsonCodecMaker}

/**
  * A write-only codec. Response projections must never be used to validate requests.
  */
trait ResponseEncoder[A] extends JsonValueCodec[A] {

  final def nullValue: A                               = null.asInstanceOf[A]
  final def decodeValue(in: JsonReader, default: A): A = in.decodeError("response only")

  final def contramap[B](f: B => A): ResponseEncoder[B] =
    (value, out) => encodeValue(f(value), out)

}

object ResponseEncoder {

  def apply[A](using encoder: ResponseEncoder[A]): ResponseEncoder[A] = encoder

  inline def derived[A]: ResponseEncoder[A] = make[A](false)

  private[response] inline def make[A](inline recursive: Boolean): ResponseEncoder[A] = {
    // Category totals contain subcategories. Recursion is only enabled for writing.
    val codec = JsonCodecMaker.make[A](
      CodecMakerConfig
        .withEncodingOnly(true)
        .withAllowRecursiveTypes(recursive)
        .withTransientEmpty(false)
        .withTransientDefault(false)
    )
    (value, out) => codec.encodeValue(value, out)
  }

  def string[A](render: A => String): ResponseEncoder[A] =
    (value, out) => out.writeVal(render(value))

  given keyed[A](using keys: KeyedEnum[A]): ResponseEncoder[A] = string(keys.render)

  given list[A: ResponseEncoder]: ResponseEncoder[List[A]] = derived[List[A]]
  given ResponseEncoder[Map[String, Int]]                  = derived[Map[String, Int]]

}
