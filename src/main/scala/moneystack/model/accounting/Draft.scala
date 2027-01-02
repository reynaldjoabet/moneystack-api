package moneystack.model.accounting

import java.time.Instant

import resourceserver.model.jose.Subject

/**
  * An invoice or bill still being written. Nothing is posted or numbered until it is issued, which
  * turns it into a [[Document]] and removes the draft.
  *
  * @param payload
  *   the JSON of the document request
  */
final case class Draft(
    id: DraftId,
    kind: DocumentKind,
    contactId: ContactId,
    payload: String,
    createdBy: Subject,
    createdAt: Instant,
    updatedAt: Instant
)
