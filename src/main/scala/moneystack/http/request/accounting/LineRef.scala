package moneystack.http.request.accounting

import moneystack.model.accounting.*

final case class LineRef(entryId: JournalEntryId, lineNo: Int)
