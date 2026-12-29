package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum BankRuleField(val key: String) derives CanEqual {

  case Description extends BankRuleField("description")
  case Amount      extends BankRuleField("amount")

}

object BankRuleField {

  def parse(s: String): Either[String, BankRuleField] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown rule field: $s")

  def render(f: BankRuleField): String = f.key

  given JsonCodec[BankRuleField] = EnumCodec(render, parse)

}
