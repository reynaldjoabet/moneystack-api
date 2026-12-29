package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum Side derives CanEqual {

  case Debit, Credit

  def opposite: Side = this match {
    case Debit  => Credit
    case Credit => Debit
  }

}

object Side {

  def parse(s: String): Either[String, Side] = s.toLowerCase match {
    case "debit"  => Right(Debit)
    case "credit" => Right(Credit)
    case o        => Left(s"unknown side: $o")
  }

  def render(s: Side): String = s.toString.toLowerCase

  given JsonCodec[Side] = EnumCodec(render, parse)

}
