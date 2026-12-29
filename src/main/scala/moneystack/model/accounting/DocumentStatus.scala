package moneystack.model.accounting

enum DocumentStatus derives CanEqual {
  case Open, PartiallyPaid, Paid, Void
}
