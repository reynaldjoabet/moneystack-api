package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum Conjunction(val key: String) derives CanEqual {

  case All extends Conjunction("all")
  case Any extends Conjunction("any")

}

object Conjunction {

  def parse(s: String): Either[String, Conjunction] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown conjunction: $s")

  def render(c: Conjunction): String = c.key

  given JsonCodec[Conjunction] = EnumCodec(render, parse)

}
