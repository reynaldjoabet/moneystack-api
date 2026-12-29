package moneystack.http.request.accounting

import moneystack.model.FreeText

final case class NoteBody(note: Option[FreeText])
