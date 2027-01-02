package moneystack.http.response.accounting

import java.time.LocalDate

import moneystack.http.request.accounting.SaveDocumentRequest
import moneystack.model.accounting.*

final case class RecurringDocumentResponse(
    recurringDocument: RecurringDocument,
    document: SaveDocumentRequest,
    nextDue: Option[LocalDate]
)
