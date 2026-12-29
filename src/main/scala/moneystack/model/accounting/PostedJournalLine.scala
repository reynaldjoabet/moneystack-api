package moneystack.model.accounting

import moneystack.model.money.{AmountMinor, PriceMinor}

/**
  * A persisted line: the submitted amount plus its value in the ledger's base currency.
  */
final case class PostedJournalLine(
    lineNo: Int,
    accountId: LedgerAccountId,
    side: Side,
    amountMinor: PriceMinor,
    baseAmountMinor: AmountMinor,
    contactId: Option[ContactId]
)
