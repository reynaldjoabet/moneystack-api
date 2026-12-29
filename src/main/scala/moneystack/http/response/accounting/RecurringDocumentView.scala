package moneystack.http.response.accounting

import java.time.LocalDate

import moneystack.http.request.accounting.NewDocument
import moneystack.model.accounting.*

final case class RecurringDocumentView(
    recurringDocument: RecurringDocument,
    document: NewDocument,
    nextDue: Option[LocalDate]
)
