package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum BankRuleApplyTo(val key: String) derives CanEqual {

  case Deposits    extends BankRuleApplyTo("deposits")
  case Withdrawals extends BankRuleApplyTo("withdrawals")
  case Both        extends BankRuleApplyTo("both")

}

object BankRuleApplyTo {

  def parse(s: String): Either[String, BankRuleApplyTo] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown rule target: $s")

  def render(a: BankRuleApplyTo): String = a.key

  given JsonCodec[BankRuleApplyTo] = EnumCodec(render, parse)

}
