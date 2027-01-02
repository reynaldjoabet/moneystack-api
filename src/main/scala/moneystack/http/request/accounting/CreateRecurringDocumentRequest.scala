package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.accounting.NewRecurringDocument
import moneystack.model.Frequency

/**
  * @param document
  *   its `date` and `dueDate` give the first issue and its payment terms; later issues keep the
  *   same gap
  */
final case class CreateRecurringDocumentRequest(
    every: Frequency,
    interval: Option[Int],
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    document: SaveDocumentRequest
) {

  def toNewRecurringDocument: NewRecurringDocument = NewRecurringDocument(
    every = every,
    interval = interval,
    endDate = endDate,
    maxOccurrences = maxOccurrences,
    document = document.toDocumentInput
  )

}
