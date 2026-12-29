package moneystack.http.response.budget

import java.time.Instant

import moneystack.model.budget.*

/**
  * A pair its owner said is not one transfer.
  */
final case class RejectedTransfer(expense: Transaction, income: Transaction, rejectedAt: Instant)
