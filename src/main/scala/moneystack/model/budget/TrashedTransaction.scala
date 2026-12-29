package moneystack.model.budget

import java.time.Instant

/**
  * A deleted transaction, restorable until it is [[TrashedTransaction.KeepDays]] days old.
  */
final case class TrashedTransaction(transaction: Transaction, deletedAt: Instant)

object TrashedTransaction {
  val KeepDays = 30
}
