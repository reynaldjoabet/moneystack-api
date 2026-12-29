package moneystack.model.accounting

/**
  * Per-account debit/credit sums in base currency.
  */
final case class AccountTotals(accountId: LedgerAccountId, debitMinor: Long, creditMinor: Long)
