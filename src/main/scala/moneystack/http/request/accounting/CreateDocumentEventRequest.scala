package moneystack.http.request.accounting

import moneystack.model.FreeText

final case class CreateDocumentEventRequest(note: Option[FreeText])
