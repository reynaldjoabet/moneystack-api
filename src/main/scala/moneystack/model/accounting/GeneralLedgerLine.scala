package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.money.AmountMinor
import moneystack.model.FreeText

final case class GeneralLedgerLine(
    entryId: JournalEntryId,
    date: LocalDate,
    reference: Option[JournalRef],
    memo: Option[FreeText],
    debitMinor: AmountMinor,
    creditMinor: AmountMinor,
    balanceMinor: AmountMinor
)
