package moneystack.model.accounting

import java.time.Instant

import moneystack.model.FreeText
import resourceserver.model.jose.Subject

final case class DocumentEvent(
    documentId: DocumentId,
    kind: DocumentEventKind,
    note: Option[FreeText],
    by: Option[Subject],
    at: Instant
)
