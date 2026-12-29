package moneystack.model.accounting

import zio.json.JsonCodec

import moneystack.model.EnumCodec

/**
  * What produced an entry; `(source, sourceId)` is unique across the journal.
  */
enum JournalSource(val key: String) derives CanEqual {

  case Manual              extends JournalSource("manual")
  case Reversal            extends JournalSource("reversal")
  case Invoice             extends JournalSource("invoice")
  case Bill                extends JournalSource("bill")
  case Receipt             extends JournalSource("receipt")
  case BillPayment         extends JournalSource("bill_payment")
  case FxRealized          extends JournalSource("fx_realized")
  case InventoryIssue      extends JournalSource("inventory_issue")
  case InventoryAdjustment extends JournalSource("inventory_adjustment")
  case BankTransaction     extends JournalSource("bank_transaction")
  case MoneyIn             extends JournalSource("money_in")
  case MoneyOut            extends JournalSource("money_out")
  case Transfer            extends JournalSource("transfer")

}

object JournalSource {

  def parse(s: String): Either[String, JournalSource] =
    values.find(_.key == s.toLowerCase).toRight(s"unknown journal source: $s")

  def render(s: JournalSource): String = s.key

  given JsonCodec[JournalSource] = EnumCodec(render, parse)

}
