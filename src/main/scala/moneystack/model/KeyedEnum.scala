package moneystack.model

import zio.json.JsonCodec

/**
  * For the companion of an enum whose cases have a key, which is their name in JSON and in the
  * database.
  */
private[moneystack] trait KeyedEnum[A] {

  def values: Array[A]
  def key(a: A): String

  def parse(s: String): Either[String, A] =
    values.find(key(_) == s.toLowerCase).toRight(s"unknown value: $s")

  def render(a: A): String = key(a)

  given keyedEnum: KeyedEnum[A] = this

  given jsonCodec: JsonCodec[A] = EnumCodec(render, parse)

}
