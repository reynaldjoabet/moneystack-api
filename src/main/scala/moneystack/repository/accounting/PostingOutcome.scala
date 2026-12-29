package moneystack.repository.accounting

import moneystack.model.accounting.*

/**
  * What came of writing an entry to the journal.
  */
enum PostingOutcome derives CanEqual {

  case Posted(entry: JournalEntry)
  case Locked(lock: LedgerLock)
  case Duplicate(existing: JournalEntryId)

}
