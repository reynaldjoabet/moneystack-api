package moneystack.model.budget

import moneystack.model.KeyedEnum

enum RecurringTransactionKind(val key: String) derives CanEqual {

  case Subscription extends RecurringTransactionKind("subscription")
  case Bill         extends RecurringTransactionKind("bill")
  case Installment  extends RecurringTransactionKind("installment")
  case Repetitive   extends RecurringTransactionKind("repetitive")

}

object RecurringTransactionKind extends KeyedEnum[RecurringTransactionKind] {
  def key(a: RecurringTransactionKind) = a.key
}
