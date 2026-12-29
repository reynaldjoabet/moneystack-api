package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

enum DocumentEventKind(val key: String) derives CanEqual {

  case Issued   extends DocumentEventKind("issued")
  case Sent     extends DocumentEventKind("sent")
  case Payment  extends DocumentEventKind("payment")
  case Reminder extends DocumentEventKind("reminder")
  case Voided   extends DocumentEventKind("voided")

}

object DocumentEventKind {

  def parse(s: String): Either[String, DocumentEventKind] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown document event: $s")

  def render(k: DocumentEventKind): String = k.key

  given JsonCodec[DocumentEventKind] = EnumCodec(render, parse)

}
