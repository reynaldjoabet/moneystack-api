package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.AmountMinor
import moneystack.model.FreeText

/**
  * One posted line joined with its entry header, in base currency (general-ledger input).
  */
final case class GeneralLedgerPosting(
    entryId: JournalEntryId,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    accountId: LedgerAccountId,
    side: Side,
    baseAmountMinor: AmountMinor
)
