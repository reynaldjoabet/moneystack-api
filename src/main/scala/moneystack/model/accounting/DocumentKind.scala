package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

/**
  * Invoices (sales, receivable from customers) and bills (purchases, payable to vendors) mirror
  * each other; this fixes the sides and system accounts.
  */
enum DocumentKind(
    val key: String,
    val contactKind: ContactKind,
    val prefix: String,
    val settlementPrefix: String
) derives CanEqual {

  case Invoice extends DocumentKind("invoice", ContactKind.Customer, "INV", "RCPT")
  case Bill    extends DocumentKind("bill", ContactKind.Vendor, "BILL", "PAY")

  /**
    * Side of the receivable/payable line when the document is posted.
    */
  def controlSide: Side = this match {
    case Invoice => Side.Debit
    case Bill    => Side.Credit
  }

  def documentSource: JournalSource = this match {
    case Invoice => JournalSource.Invoice
    case Bill    => JournalSource.Bill
  }

  def settlementSource: JournalSource = this match {
    case Invoice => JournalSource.Receipt
    case Bill    => JournalSource.BillPayment
  }

}

object DocumentKind {

  def parse(s: String): Either[String, DocumentKind] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown document kind: $s")

  def render(k: DocumentKind): String = k.key

  given JsonCodec[DocumentKind] = EnumCodec(render, parse)

}
