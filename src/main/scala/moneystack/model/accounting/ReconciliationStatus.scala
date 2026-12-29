package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum ReconciliationStatus(val key: String) derives CanEqual {

  case Open   extends ReconciliationStatus("open")
  case Closed extends ReconciliationStatus("closed")

}

object ReconciliationStatus {

  def parse(s: String): Either[String, ReconciliationStatus] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown status: $s")

  def render(s: ReconciliationStatus): String = s.key

  given JsonCodec[ReconciliationStatus] = EnumCodec(render, parse)

}
