package moneystack.model.budget

import moneystack.model.KeyedEnum

enum TransactionKind(val key: String) derives CanEqual {

  case Income   extends TransactionKind("income")
  case Expense  extends TransactionKind("expense")
  case Transfer extends TransactionKind("transfer")

}

object TransactionKind extends KeyedEnum[TransactionKind] { def key(a: TransactionKind) = a.key }
