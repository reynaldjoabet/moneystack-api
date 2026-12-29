package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum BankRuleOperator(val key: String) derives CanEqual {

  case Contains    extends BankRuleOperator("contains")
  case Equals      extends BankRuleOperator("equals")
  case StartsWith  extends BankRuleOperator("starts_with")
  case EndsWith    extends BankRuleOperator("ends_with")
  case GreaterThan extends BankRuleOperator("greater_than")
  case LessThan    extends BankRuleOperator("less_than")

}

object BankRuleOperator {

  def parse(s: String): Either[String, BankRuleOperator] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown rule operator: $s")

  def render(o: BankRuleOperator): String = o.key

  given JsonCodec[BankRuleOperator] = EnumCodec(render, parse)

}
