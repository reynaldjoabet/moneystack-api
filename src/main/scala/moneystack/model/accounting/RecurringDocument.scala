package moneystack.model.accounting

import java.time.{Instant, LocalDate}

import moneystack.model.Frequency
import resourceserver.model.jose.Subject

/**
  * A template issued every `interval` x `every` from `startDate`. Each issue keeps the template's
  * gap between issue and due date. Occurrence n is issued at most once.
  */
final case class RecurringDocument(
    id: RecurringDocumentId,
    kind: DocumentKind,
    contactId: ContactId,
    payload: String,
    every: Frequency,
    interval: Int,
    startDate: LocalDate,
    endDate: Option[LocalDate],
    maxOccurrences: Option[Int],
    nextIndex: Int,
    active: Boolean,
    createdBy: Subject,
    createdAt: Instant
) {

  def due(n: Int): Option[LocalDate] =
    Option
      .when(n >= 0 && maxOccurrences.forall(n < _))(startDate.plus(n.toLong * interval, every.unit))
      .filter(d => endDate.forall(!d.isAfter(_)))

}
