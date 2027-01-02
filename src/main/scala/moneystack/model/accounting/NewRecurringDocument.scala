package moneystack.model.accounting

import java.time.LocalDate

import moneystack.model.Frequency

/**
  * @param document
  *   its `date` and `dueDate` give the first issue and its payment terms; later issues keep the
  *   same gap
  */
final case class NewRecurringDocument(
    every: Frequency,
    interval: Option[Int],
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    document: DocumentInput
)
