package moneystack.model.accounting

import java.time.LocalDate

final case class RecurringDocumentView(
    recurringDocument: RecurringDocument,
    document: DocumentInput,
    nextDue: Option[LocalDate]
)
