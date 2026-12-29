package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum BankTransactionStatus(val key: String) derives CanEqual {

  case Uncategorized extends BankTransactionStatus("uncategorized")
  case Categorized   extends BankTransactionStatus("categorized")
  case Excluded      extends BankTransactionStatus("excluded")

}

object BankTransactionStatus {

  def parse(s: String): Either[String, BankTransactionStatus] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown bank transaction status: $s")

  def render(s: BankTransactionStatus): String = s.key

  given JsonCodec[BankTransactionStatus] = EnumCodec(render, parse)

}
