package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.FreeText

/**
  * A ledger line on an account, raw, for reconciliation.
  */
final case class AccountLine(
    entryId: JournalEntryId,
    lineNo: Int,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    side: Side,
    amountMinor: Long,
    baseAmountMinor: Long,
    cleared: Boolean
)
