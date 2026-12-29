package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum ItemKind(val key: String) derives CanEqual {

  case Service      extends ItemKind("service")
  case NonInventory extends ItemKind("non_inventory")
  case Inventory    extends ItemKind("inventory")

}

object ItemKind {

  def parse(s: String): Either[String, ItemKind] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown item kind: $s")

  def render(k: ItemKind): String = k.key

  given JsonCodec[ItemKind] = EnumCodec(render, parse)

}
