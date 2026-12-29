package moneystack.model.accounting

/**
  * Entries are immutable once posted; corrections go through a reversing entry.
  */
final case class JournalEntry(header: JournalHeader, lines: List[PostedJournalLine])
