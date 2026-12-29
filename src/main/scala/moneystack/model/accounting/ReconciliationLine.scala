package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.FreeText

/**
  * A ledger line on the reconciled account, signed in its normal direction (debits increase a bank
  * account).
  */
final case class ReconciliationLine(
    entryId: JournalEntryId,
    lineNo: Int,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    amountMinor: Long,
    cleared: Boolean
)
