package moneystack.model.accounting

import moneystack.model.money.PriceMinor

/**
  * A line as submitted, in the entry's currency. `contactId` tags the counterparty.
  */
final case class JournalLine(
    accountId: LedgerAccountId,
    side: Side,
    amountMinor: PriceMinor,
    contactId: Option[ContactId]
)
