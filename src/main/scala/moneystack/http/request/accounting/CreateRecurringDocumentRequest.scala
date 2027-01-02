package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.NewRecurringDocument
import moneystack.model.Frequency

final case class CreateRecurringDocumentRequest(
    every: Frequency,
    interval: Option[Int],
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    document: SaveDocumentRequest
) {

  def newRecurringDocument: NewRecurringDocument = NewRecurringDocument(
    every = every,
    interval = interval,
    endDate = endDate,
    maxOccurrences = maxOccurrences,
    document = document.documentInput
  )

}
