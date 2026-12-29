package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum ContactKind(val key: String) derives CanEqual {

  case Customer extends ContactKind("customer")
  case Vendor   extends ContactKind("vendor")

}

object ContactKind {

  def parse(s: String): Either[String, ContactKind] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown contact kind: $s")

  def render(k: ContactKind): String = k.key

  given JsonCodec[ContactKind] = EnumCodec(render, parse)

}
