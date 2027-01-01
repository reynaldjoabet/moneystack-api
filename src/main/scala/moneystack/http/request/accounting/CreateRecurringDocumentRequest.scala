package moneystack.http.request.accounting

import java.time.LocalDate

import moneystack.model.Frequency

/**
  * `document.date` and `dueDate` give the first issue and its payment terms; later issues keep the
  * same gap.
  */
final case class CreateRecurringDocumentRequest(
    every: Frequency,
    interval: Option[Int],
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    document: SaveDocumentRequest
)
