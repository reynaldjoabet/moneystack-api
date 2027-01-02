package moneystack.model.budget

import java.time.Instant

/**
  * A pair its owner said is not one transfer.
  */
final case class RejectedTransfer(
    expense: Transaction,
    income: Transaction,
    rejectedAt: Instant
)
